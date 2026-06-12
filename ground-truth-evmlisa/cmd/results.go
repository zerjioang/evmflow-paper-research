package cmd

import (
	"fmt"
	"os"
	"text/tabwriter"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var resultsCmd = &cobra.Command{
	Use:   "results",
	Short: "Display comparison results between evmlisa and evmflow",
	RunE:  runResults,
}

func init() {
	rootCmd.AddCommand(resultsCmd)
}

func runResults(cmd *cobra.Command, args []string) error {
	contractDirs, err := storage.ListContractDirs(dataDir, chain)
	if err != nil {
		return fmt.Errorf("list contracts: %w", err)
	}

	w := tabwriter.NewWriter(os.Stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintln(w, "CONTRACT\tBASELINE\tSECTION\tEVMLISA_BLOCKS\tEVMLISA_EDGES\tDEAD\tEVMFLOW_BLOCKS\tEVMFLOW_EDGES\tMATCHED\tSPURIOUS\tMISSING\tPRECISION\tRECALL\tF1_SCORE\tJACCARD")

	for _, addr := range contractDirs {
		// --- Normal baseline ---
		printBaselineRows(w, addr, "normal",
			"cfg_comparison.json", "evmlisa_cfg.json")

		// --- Sound baseline ---
		printBaselineRows(w, addr, "sound",
			"cfg_comparison_sound.json", "evmlisa_sound_cfg.json")
	}
	w.Flush()
	return nil
}

func printBaselineRows(w *tabwriter.Writer, addr, baseline, comparisonFile, dotConfigFile string) {
	var metrics analysis.ComparisonMetrics
	if err := storage.ReadJSON(dataDir, chain, addr, comparisonFile, &metrics); err != nil {
		return
	}

	// Fallback for Tool1 counts
	var dotMetrics analysis.EvmLisaDotMetrics
	_ = storage.ReadJSON(dataDir, chain, addr, dotConfigFile, &dotMetrics)

	// Constructor
	cons := metrics.ConstructorMetrics
	if cons.Tool1Blocks == 0 && dotMetrics.Constructor.Blocks > 0 {
		cons.Tool1Blocks = dotMetrics.Constructor.Blocks
		cons.Tool1Edges = dotMetrics.Constructor.Edges
		cons.Tool1DeadBlocks = dotMetrics.Constructor.DeadBlocks
	}
	if cons.Tool2Blocks > 0 || cons.Tool1Blocks > 0 {
		printSectionRow(w, addr, baseline, "constructor", cons)
	}

	// Runtime
	rt := metrics.RuntimeMetrics
	if rt.Tool1Blocks == 0 && dotMetrics.Runtime.Blocks > 0 {
		rt.Tool1Blocks = dotMetrics.Runtime.Blocks
		rt.Tool1Edges = dotMetrics.Runtime.Edges
		rt.Tool1DeadBlocks = dotMetrics.Runtime.DeadBlocks
	}
	if rt.Tool2Blocks > 0 || rt.Tool1Blocks > 0 {
		printSectionRow(w, addr, baseline, "runtime", rt)
	}
}

func printSectionRow(w *tabwriter.Writer, addr, baseline, section string, m analysis.EdgeMetrics) {
	fmt.Fprintf(w, "%s\t%s\t%s\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%.3f\t%.3f\t%.3f\t%.3f\n",
		addr,
		baseline,
		section,
		m.Tool1Blocks,
		m.Tool1Edges,
		m.Tool1DeadBlocks,
		m.Tool2Blocks,
		m.Tool2Edges,
		m.MatchedEdges,
		m.SpuriousEdges,
		m.MissingEdges,
		m.Precision,
		m.Recall,
		m.F1,
		m.Jaccard,
	)
}
