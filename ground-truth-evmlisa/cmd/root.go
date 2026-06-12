package cmd

import (
	"fmt"
	"os"

	"github.com/spf13/cobra"
)

var (
	dataDir string
	chain   string
	apiKey  string
)

var rootCmd = &cobra.Command{
	Use:   "cfg-ground-truth",
	Short: "Generate CFG ground-truth datasets for tool evaluation and benchmarking",
}

// Execute is the CLI entrypoint.
func Execute() {
	if err := rootCmd.Execute(); err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}

func init() {
	rootCmd.PersistentFlags().StringVar(&dataDir, "data-dir", "data", "root directory for downloaded contract data")
	rootCmd.PersistentFlags().StringVar(&chain, "chain", "ethereum", "chain to operate on (ethereum, polygon, bsc, arbitrum, optimism, base, avalanche)")
	rootCmd.PersistentFlags().StringVar(&apiKey, "api-key", "", "Etherscan-compatible API key")
}
