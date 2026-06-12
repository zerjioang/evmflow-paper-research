package cmd

import (
	"fmt"
	"os"
	"path/filepath"
	"text/tabwriter"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/chains"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var statusAll bool

var statusCmd = &cobra.Command{
	Use:   "status",
	Short: "Show per-chain download and analysis progress",
	RunE:  runStatus,
}

func init() {
	statusCmd.Flags().BoolVar(&statusAll, "all", false, "show status for all chains")
	rootCmd.AddCommand(statusCmd)
}

func runStatus(cmd *cobra.Command, args []string) error {
	var chainSlugs []string
	if statusAll {
		for slug := range chains.BuiltinChains {
			chainSlugs = append(chainSlugs, slug)
		}
	} else {
		chainSlugs = []string{chain}
	}

	w := tabwriter.NewWriter(os.Stdout, 0, 0, 2, ' ', 0)
	fmt.Fprintln(w, "CHAIN\tTOTAL\tDOWNLOADED\tCOMPILED\tEVMLISA\tEVMFLOW")

	for _, slug := range chainSlugs {
		dbPath := filepath.Join(dataDir, "state", slug+".db")
		if _, err := os.Stat(dbPath); os.IsNotExist(err) {
			fmt.Fprintf(w, "%s\t-\t-\t-\t-\t-\n", slug)
			continue
		}

		stateDB, err := storage.OpenState(dbPath)
		if err != nil {
			fmt.Fprintf(w, "%s\tERROR: %v\n", slug, err)
			continue
		}

		counts, err := stateDB.StatusCounts(slug)
		stateDB.Close()
		if err != nil {
			fmt.Fprintf(w, "%s\tERROR: %v\n", slug, err)
			continue
		}

		total := counts["total"]
		pct := func(n int) string {
			if total == 0 {
				return "0%"
			}
			return fmt.Sprintf("%d (%.0f%%)", n, float64(n)/float64(total)*100)
		}

		fmt.Fprintf(w, "%s\t%d\t%s\t%s\t%s\t%s\n",
			slug, total,
			pct(counts["downloaded"]),
			pct(counts["compiled"]),
			pct(counts["slither"]),
			pct(counts["compared"]),
		)
	}
	w.Flush()
	return nil
}
