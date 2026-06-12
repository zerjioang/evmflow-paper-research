package cmd

import (
	"encoding/csv"
	"fmt"
	"io"
	"log"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"sync/atomic"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/chains"
	"github.com/evmflow-security/etherscan-go/internal/etherscan"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var (
	downloadCSV     string
	downloadSource  bool
	downloadLimit   int
	downloadWorkers int
)

var downloadCmd = &cobra.Command{
	Use:   "download",
	Short: "Stream download contract bytecode from CSV (minimal API calls)",
	RunE:  runDownload,
}

func init() {
	downloadCmd.Flags().StringVar(&downloadCSV, "csv", "", "path to CSV file (contract_address,deployment_block,eth_balance)")
	downloadCmd.MarkFlagRequired("csv")
	downloadCmd.Flags().BoolVar(&downloadSource, "source", false, "also fetch verified source code/ABI (2 calls for unverified)")
	downloadCmd.Flags().IntVar(&downloadLimit, "limit", 0, "stop after N contracts (0 = unlimited)")
	downloadCmd.Flags().IntVar(&downloadWorkers, "workers", 1, "concurrent download goroutines")
	rootCmd.AddCommand(downloadCmd)
}

func runDownload(cmd *cobra.Command, args []string) error {
	dbPath := filepath.Join(dataDir, "state", chain+".db")
	if err := os.MkdirAll(filepath.Dir(dbPath), 0755); err != nil {
		return fmt.Errorf("create state dir: %w", err)
	}

	stateDB, err := storage.OpenState(dbPath)
	if err != nil {
		return fmt.Errorf("open state: %w", err)
	}
	defer stateDB.Close()

	log.Printf("[INFO] downloading chain=%s data-dir=%s csv=%s source=%v workers=%d", chain, dataDir, downloadCSV, downloadSource, downloadWorkers)

	ctx := cmd.Context()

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

	// Open CSV file
	f, err := os.Open(downloadCSV)
	if err != nil {
		return fmt.Errorf("open CSV: %w", err)
	}
	defer f.Close()

	// Setup client & downloader
	limiter := etherscan.NewLimiter(3, 100_000)
	client := etherscan.NewClient(chainCfg.APIURL, chainCfg.ChainID, apiKey, limiter)
	downloader := etherscan.NewDownloader(client, stateDB, dataDir, chain)

	// Setup concurrency & stats
	sem := make(chan struct{}, downloadWorkers)
	var wg sync.WaitGroup
	var downloaded, skipped, failed int64

	// Stream CSV
	r := csv.NewReader(f)
	r.FieldsPerRecord = 3 // contract_address, deployment_block, eth_balance

	// Skip header
	_, err = r.Read()
	if err != nil {
		return fmt.Errorf("read CSV header: %w", err)
	}

	processed := 0
	for {
		select {
		case <-ctx.Done():
			wg.Wait()
			return ctx.Err()
		default:
		}

		record, err := r.Read()
		if err == io.EOF {
			break
		}
		if err != nil {
			log.Printf("[WARN] CSV read error: %v", err)
			continue
		}

		address := strings.TrimSpace(record[0])
		if address == "" {
			continue
		}

		// Check limit
		if downloadLimit > 0 && processed >= downloadLimit {
			break
		}
		processed++

		wg.Add(1)
		go func(addr string) {
			defer wg.Done()
			sem <- struct{}{}
			defer func() { <-sem }()

			// Check if already downloaded before dispatch
			existing, err := stateDB.GetContract(chain, addr)
			if err == nil && existing != nil && existing.Downloaded == 1 {
				log.Printf("[INFO] skipped %s (already downloaded)", addr)
				atomic.AddInt64(&skipped, 1)
				return
			}

			if err := downloader.DownloadByAddress(ctx, addr, downloadSource); err != nil {
				log.Printf("[WARN] download %s: %v", addr, err)
				atomic.AddInt64(&failed, 1)
				return
			}

			atomic.AddInt64(&downloaded, 1)
		}(address)
	}

	wg.Wait()

	log.Printf("[INFO] download complete: %d downloaded, %d skipped, %d failed", downloaded, skipped, failed)
	return nil
}
