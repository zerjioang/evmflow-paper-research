package cmd

import (
	"fmt"
	"log"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/etherscan"
)

var exportCmd = &cobra.Command{
	Use:   "export",
	Short: "Export verified contracts from HTML to CSV",
	RunE:  runExport,
}

var exportHTML string
var exportOutput string

func init() {
	exportCmd.Flags().StringVar(&exportHTML, "html", "samples/verified-contracts.html", "input HTML file from verified contracts page")
	exportCmd.Flags().StringVar(&exportOutput, "output", "contracts.csv", "output CSV file")
	rootCmd.AddCommand(exportCmd)
}

func runExport(cmd *cobra.Command, args []string) error {
	log.Printf("[INFO] parsing HTML: %s", exportHTML)
	contracts, err := etherscan.ParseVerifiedContractsHTML(exportHTML)
	if err != nil {
		return fmt.Errorf("parse HTML: %w", err)
	}

	log.Printf("[INFO] extracted %d contracts", len(contracts))
	if err := etherscan.SaveContractsAsCSV(exportOutput, contracts); err != nil {
		return fmt.Errorf("save CSV: %w", err)
	}

	log.Printf("[INFO] exported to %s", exportOutput)
	return nil
}
