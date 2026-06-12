package cmd

import (
	"fmt"
	"log"
	"os"
	"path/filepath"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/chains"
	"github.com/evmflow-security/etherscan-go/internal/etherscan"
	"github.com/evmflow-security/etherscan-go/internal/importer"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var (
	syncLimit   int
	syncHTML    string
	syncCSV     string
	syncLocalDir string
)

var syncCmd = &cobra.Command{
	Use:   "sync",
	Short: "Download verified contracts from Etherscan",
	RunE:  runSync,
}

func init() {
	syncCmd.Flags().IntVar(&syncLimit, "limit", 0, "maximum number of contracts to download (0 = unlimited)")
	syncCmd.Flags().StringVar(&syncHTML, "html", "", "parse verified contracts from HTML file (samples/verified-contracts.html)")
	syncCmd.Flags().StringVar(&syncCSV, "csv", "", "load verified contracts from CSV file")
	syncCmd.Flags().StringVar(&syncLocalDir, "local-dir", "", "import contracts from a local directory of .sol files")
	rootCmd.AddCommand(syncCmd)
}

func runSync(cmd *cobra.Command, args []string) error {
	dbPath := filepath.Join(dataDir, "state", chain+".db")
	if err := os.MkdirAll(filepath.Dir(dbPath), 0755); err != nil {
		return fmt.Errorf("create state dir: %w", err)
	}

	stateDB, err := storage.OpenState(dbPath)
	if err != nil {
		return fmt.Errorf("open state: %w", err)
	}
	defer stateDB.Close()

	log.Printf("[INFO] syncing chain=%s data-dir=%s", chain, dataDir)

	ctx := cmd.Context()
	var syncErr error

	if syncLocalDir != "" {
		log.Printf("[INFO] importing contracts from local directory: %s", syncLocalDir)
		syncErr = importer.SyncFromLocalDir(dataDir, chain, syncLocalDir, stateDB)
		if syncErr != nil {
			return fmt.Errorf("sync from local directory failed: %w", syncErr)
		}
		return nil
	}

	chainCfg, err := chains.Get(chain)
	if err != nil {
		return err
	}

	if apiKey == "" {
		apiKey = os.Getenv("ETHERSCAN_API_KEY")
	}
	if apiKey == "" {
		return fmt.Errorf("--api-key or ETHERSCAN_API_KEY is required")
	}

	var count int
	limiter := etherscan.NewLimiter(3, 100_000)
	client := etherscan.NewClient(chainCfg.APIURL, chainCfg.ChainID, apiKey, limiter)
	downloader := etherscan.NewDownloader(client, stateDB, dataDir, chain)

	if syncHTML != "" {
		log.Printf("[INFO] parsing verified contracts from HTML: %s", syncHTML)
		count, syncErr = downloader.SyncFromHTML(ctx, syncHTML)
	} else if syncCSV != "" {
		log.Printf("[INFO] loading verified contracts from CSV: %s", syncCSV)
		count, syncErr = downloader.SyncFromCSV(ctx, syncCSV)
	} else {
		count, syncErr = downloader.Sync(ctx)
	}

	if syncErr != nil {
		return fmt.Errorf("sync failed after %d contracts: %w", count, syncErr)
	}

	log.Printf("[INFO] sync complete: %d contracts downloaded", count)
	return nil
}
