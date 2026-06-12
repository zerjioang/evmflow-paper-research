package cmd

import (
	"fmt"
	"os"
	"text/tabwriter"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var summaryRemoveOutliers bool

var summaryCmd = &cobra.Command{
	Use:   "summary",
	Short: "Aggregate CFG comparison statistics across all contracts",
	Long: `Computes mean, median, stddev, min, max across all analyzed contracts.
Separates normal and sound baselines. Excludes outliers automatically
via MAD (Median Absolute Deviation) on F1 score.

Output is paper-ready: Mean ± StdDev format for direct inclusion in tables.`,
	RunE: runSummary,
}

func init() {
	summaryCmd.Flags().BoolVar(&summaryRemoveOutliers, "remove-outliers", false,
		"Exclude outlier contracts detected via MAD on F1 score")
	rootCmd.AddCommand(summaryCmd)
}

func runSummary(cmd *cobra.Command, args []string) error {
	contractDirs, err := storage.ListContractDirs(dataDir, chain)
	if err != nil {
		return fmt.Errorf("list contracts: %w", err)
	}

	// Collect runtime metrics for normal and sound baselines
	var normalRows []analysis.ContractMetricsRow
	var soundRows []analysis.ContractMetricsRow

	for _, addr := range contractDirs {
		// Normal baseline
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

		// Sound baseline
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

	normalSummary := analysis.ComputeSummary("normal", normalRows, summaryRemoveOutliers)
	soundSummary := analysis.ComputeSummary("sound", soundRows, summaryRemoveOutliers)

	// Print results
	w := tabwriter.NewWriter(os.Stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintln(w, "=== Runtime Aggregate Metrics ===")
	fmt.Fprintln(w)

	fmt.Fprintf(w, "METRIC\t%s (n=%d)\t\t\t\t\t%s (n=%d)\t\t\t\t\n",
		normalSummary.Baseline, normalSummary.Count,
		soundSummary.Baseline, soundSummary.Count)
	fmt.Fprintf(w, "\tMean\tMedian\tStdDev\tMin\tMax\tMean\tMedian\tStdDev\tMin\tMax\n")

	metricOrder := []string{
		"EvmLisaBlocks", "EvmLisaEdges", "EvmFlowBlocks", "EvmFlowEdges",
		"EvmLisaDeadBlocks",
		"EvmFlowPrecision", "EvmFlowRecall", "EvmFlowF1", "Jaccard",
		"EdgeInflationRatio",
		"EvmFlowMatched", "EvmFlowSpurious", "EvmFlowMissing",
	}

	// Integer-valued metrics — use integer formatting
	intMetrics := map[string]bool{
		"EvmLisaBlocks": true, "EvmLisaEdges": true,
		"EvmFlowBlocks": true, "EvmFlowEdges": true,
		"EvmLisaDeadBlocks": true,
		"EvmFlowMatched": true, "EvmFlowSpurious": true, "EvmFlowMissing": true,
	}

	for _, name := range metricOrder {
		ns, nok := normalSummary.Metrics[name]
		ss, sok := soundSummary.Metrics[name]
		if !nok && !sok {
			continue
		}
		if intMetrics[name] {
			fmt.Fprintf(w, "%s\t%.0f\t%.0f\t%.1f\t%.0f\t%.0f\t%.0f\t%.0f\t%.1f\t%.0f\t%.0f\n",
				name,
				ns.Mean, ns.Median, ns.StdDev, ns.Min, ns.Max,
				ss.Mean, ss.Median, ss.StdDev, ss.Min, ss.Max,
			)
		} else {
			fmt.Fprintf(w, "%s\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\n",
				name,
				ns.Mean, ns.Median, ns.StdDev, ns.Min, ns.Max,
				ss.Mean, ss.Median, ss.StdDev, ss.Min, ss.Max,
			)
		}
	}
	w.Flush()

	// Print excluded contracts
	if len(normalSummary.Excluded) > 0 {
		fmt.Printf("\nExcluded outliers (normal): %v\n", normalSummary.Excluded)
	}
	if len(soundSummary.Excluded) > 0 {
		fmt.Printf("Excluded outliers (sound): %v\n", soundSummary.Excluded)
	}

	return nil
}
