package cmd

import (
	"fmt"
	"math"
	"os"
	"text/tabwriter"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var outliersOnlyOutliers bool

var outliersCmd = &cobra.Command{
	Use:   "outliers",
	Short: "Show detailed outlier analysis for all contracts",
	Long: `Detects and displays outlier contracts using MAD (Median Absolute Deviation)
on F1 score. Shows deviation, MAD, and threshold for each contract
across both normal and sound baselines.

Use this to understand which contracts are excluded from aggregate
statistics and why.`,
	RunE: runOutliers,
}

func init() {
	outliersCmd.Flags().BoolVar(&outliersOnlyOutliers, "only-outliers", true,
		"Only show contracts flagged as outliers (default true). Use --only-outliers=false to show all.")
	rootCmd.AddCommand(outliersCmd)
}

func runOutliers(cmd *cobra.Command, args []string) error {
	contractDirs, err := storage.ListContractDirs(dataDir, chain)
	if err != nil {
		return fmt.Errorf("list contracts: %w", err)
	}

	var normalRows []analysis.ContractMetricsRow
	var soundRows []analysis.ContractMetricsRow

	for _, addr := range contractDirs {
		var normalCmp analysis.ComparisonMetrics
		if err := storage.ReadJSON(dataDir, chain, addr, "cfg_comparison.json", &normalCmp); err != nil {
			continue
		}
		if normalCmp.RuntimeMetrics.Tool2Blocks > 0 || normalCmp.RuntimeMetrics.Tool1Blocks > 0 {
			normalRows = append(normalRows, analysis.ContractMetricsRow{
				Contract: addr,
				Metrics:  normalCmp.RuntimeMetrics,
			})
		}

		var soundCmp analysis.ComparisonMetrics
		if err := storage.ReadJSON(dataDir, chain, addr, "cfg_comparison_sound.json", &soundCmp); err != nil {
			continue
		}
		if soundCmp.RuntimeMetrics.Tool2Blocks > 0 || soundCmp.RuntimeMetrics.Tool1Blocks > 0 {
			soundRows = append(soundRows, analysis.ContractMetricsRow{
				Contract: addr,
				Metrics:  soundCmp.RuntimeMetrics,
			})
		}
	}

	if len(normalRows) == 0 && len(soundRows) == 0 {
		fmt.Println("No comparison data found. Run 'analyze --phase all' first.")
		return nil
	}

	normalRows, normalDegenerate := filterDegenerate(normalRows)
	soundRows, soundDegenerate := filterDegenerate(soundRows)

	printOutlierTable("Normal Baseline", normalRows, outliersOnlyOutliers)
	if len(normalDegenerate) > 0 {
		fmt.Printf("  Degenerate (0 edges both tools): %v\n", normalDegenerate)
	}
	fmt.Println()
	printOutlierTable("Sound Baseline", soundRows, outliersOnlyOutliers)
	if len(soundDegenerate) > 0 {
		fmt.Printf("  Degenerate (0 edges both tools): %v\n", soundDegenerate)
	}

	return nil
}

func printOutlierTable(title string, rows []analysis.ContractMetricsRow, onlyOutliers bool) {
	if len(rows) == 0 {
		return
	}

	madResult, outlierFlags := analysis.ComputeMAD(rows)

	fmt.Printf("=== %s (n=%d) ===\n", title, len(rows))
	fmt.Printf("Median F1: %.3f  MAD: %.3f  Threshold: %.3f (3.5 x MAD)\n\n",
		madResult.MedianF1, madResult.MAD, madResult.Threshold)

	w := tabwriter.NewWriter(os.Stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintf(w, "CONTRACT\tF1\tDEVIATION\tSTATUS\tEvmLisaBlocks\tEvmFlowBlocks\tEvmLisaEdges\tEvmFlowEdges\tMatched\tSpurious\tMissing\tDead\n")

	outlierCount := 0
	for i, r := range rows {
		isOutlier := outlierFlags[i]
		if isOutlier {
			outlierCount++
		} else if onlyOutliers {
			continue // skip non-outliers when filtering
		}
		dev := math.Abs(r.Metrics.F1 - madResult.MedianF1)
		status := "ok"
		if isOutlier {
			status = "OUTLIER"
		}
		fmt.Fprintf(w, "%s\t%.3f\t%.3f\t%s\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%d\n",
			r.Contract, r.Metrics.F1, dev, status,
			r.Metrics.Tool1Blocks, r.Metrics.Tool2Blocks,
			r.Metrics.Tool1Edges, r.Metrics.Tool2Edges,
			r.Metrics.MatchedEdges, r.Metrics.SpuriousEdges,
			r.Metrics.MissingEdges, r.Metrics.Tool1DeadBlocks,
		)
	}
	w.Flush()
	fmt.Printf("\nOutliers: %d / %d\n", outlierCount, len(rows))
}

func filterDegenerate(rows []analysis.ContractMetricsRow) ([]analysis.ContractMetricsRow, []string) {
	viable := make([]analysis.ContractMetricsRow, 0, len(rows))
	var degenerate []string
	for _, r := range rows {
		if r.Metrics.Tool1Edges == 0 && r.Metrics.Tool2Edges == 0 {
			degenerate = append(degenerate, r.Contract)
		} else {
			viable = append(viable, r)
		}
	}
	return viable, degenerate
}
