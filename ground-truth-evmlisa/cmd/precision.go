package cmd

import (
	"fmt"
	"os"
	"text/tabwriter"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var precisionRemoveOutliers bool

var precisionCmd = &cobra.Command{
	Use:   "precision",
	Short: "Frequency counts of contracts meeting quality thresholds",
	Long: `Shows the percentage of contracts meeting key quality thresholds
(Missing=0, Recall=1, Precision ≥ 0.8, Precision ≥ 0.9, F1 ≥ 0.9).

Separates normal and sound baselines. Supports --remove-outliers
to exclude statistical outliers via MAD on F1.`,
	RunE: runPrecision,
}

func init() {
	precisionCmd.Flags().BoolVar(&precisionRemoveOutliers, "remove-outliers", false,
		"Exclude outlier contracts detected via MAD on F1 score")
	rootCmd.AddCommand(precisionCmd)
}

func runPrecision(cmd *cobra.Command, args []string) error {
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

	normalRows, normalDeg := filterDegenerate(normalRows)
	soundRows, soundDeg := filterDegenerate(soundRows)
	normalFiltered := filterOutliers(normalRows, precisionRemoveOutliers)
	soundFiltered := filterOutliers(soundRows, precisionRemoveOutliers)

	if len(normalDeg) > 0 || len(soundDeg) > 0 {
		fmt.Printf("Degenerate excluded (0 edges both tools): normal %d, sound %d\n",
			len(normalDeg), len(soundDeg))
	}

	fmt.Printf("=== Quality Thresholds (Runtime) ===\n")
	if precisionRemoveOutliers {
		fmt.Printf("Outliers excluded: normal %d, sound %d\n\n",
			len(normalRows)-len(normalFiltered), len(soundRows)-len(soundFiltered))
	}

	w := tabwriter.NewWriter(os.Stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintf(w, "Metric\tNormal (n=%d)\t\tSound (n=%d)\t\n", len(normalFiltered), len(soundFiltered))
	fmt.Fprintf(w, "\tCount\t%%\tCount\t%%\n")

	thresholds := []struct {
		name string
		fn   func(analysis.EdgeMetrics) bool
	}{
		{"Missing = 0", func(m analysis.EdgeMetrics) bool { return m.MissingEdges == 0 }},
		{"Recall = 1", func(m analysis.EdgeMetrics) bool { return m.Recall >= 0.999 }},
		{"Precision ≥ 0.8", func(m analysis.EdgeMetrics) bool { return m.Precision >= 0.8 }},
		{"Precision ≥ 0.9", func(m analysis.EdgeMetrics) bool { return m.Precision >= 0.9 }},
		{"F1 ≥ 0.8", func(m analysis.EdgeMetrics) bool { return m.F1 >= 0.8 }},
		{"F1 ≥ 0.9", func(m analysis.EdgeMetrics) bool { return m.F1 >= 0.9 }},
	}

	for _, t := range thresholds {
		nCount := countIf(normalFiltered, t.fn)
		sCount := countIf(soundFiltered, t.fn)
		fmt.Fprintf(w, "%s\t%d\t%.1f%%\t%d\t%.1f%%\n",
			t.name,
			nCount, pct(nCount, len(normalFiltered)),
			sCount, pct(sCount, len(soundFiltered)),
		)
	}
	w.Flush()

	return nil
}

func filterOutliers(rows []analysis.ContractMetricsRow, remove bool) []analysis.ContractMetricsRow {
	if !remove || len(rows) < 4 {
		return rows
	}
	outlierIdx := analysis.DetectOutliersMAD(rows)
	filtered := make([]analysis.ContractMetricsRow, 0, len(rows))
	for i, r := range rows {
		if !outlierIdx[i] {
			filtered = append(filtered, r)
		}
	}
	return filtered
}

func countIf(rows []analysis.ContractMetricsRow, fn func(analysis.EdgeMetrics) bool) int {
	count := 0
	for _, r := range rows {
		if fn(r.Metrics) {
			count++
		}
	}
	return count
}

func pct(count, total int) float64 {
	if total == 0 {
		return 0
	}
	return float64(count) / float64(total) * 100
}
