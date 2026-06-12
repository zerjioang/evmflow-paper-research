package cmd

import (
	"context"
	"fmt"
	"log"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/chains"
	"github.com/evmflow-security/etherscan-go/internal/etherscan"
)

var testAPICmd = &cobra.Command{
	Use:   "test-api",
	Short: "Test Etherscan API connectivity and key validity",
	RunE:  runTestAPI,
}

var testAddress string

func init() {
	testAPICmd.Flags().StringVar(&testAddress, "address", "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48", "contract address to test (default: USDC)")
	rootCmd.AddCommand(testAPICmd)
}

func runTestAPI(cmd *cobra.Command, args []string) error {
	chainCfg, err := chains.Get(chain)
	if err != nil {
		return err
	}

	if apiKey == "" {
		return fmt.Errorf("--api-key required")
	}

	log.Printf("[INFO] Testing API connection")
	log.Printf("[INFO] Chain: %s", chain)
	log.Printf("[INFO] API URL: %s", chainCfg.APIURL)
	log.Printf("[INFO] Test address: %s", testAddress)

	limiter := etherscan.NewLimiter(3, 100_000)
	client := etherscan.NewClient(chainCfg.APIURL, chainCfg.ChainID, apiKey, limiter)

	ctx := context.Background()

	// Test GetSourceCode
	log.Printf("\n[TEST] GetSourceCode")
	log.Printf("[DEBUG] Request: GET %s?module=contract&action=getsourcecode&address=%s&apikey=***", chainCfg.APIURL, testAddress)
	resp, err := client.GetSourceCode(ctx, testAddress)
	if err != nil {
		log.Printf("[FAIL] %v", err)
		log.Printf("\n[DEBUG] Common issues:")
		log.Printf("  - Invalid or inactive API key")
		log.Printf("  - API quota exhausted (limit: 100k requests/day, rate: 3 req/sec)")
		log.Printf("  - Contract not verified on this chain")
		log.Printf("  - Network/firewall blocking access to Etherscan API")
		return err
	}

	if len(resp.Result) == 0 {
		log.Printf("[WARN] No source code found for %s (contract may not be verified)", testAddress)
		return nil
	}

	info := resp.Result[0]
	log.Printf("[OK] Contract: %s", info.ContractName)
	log.Printf("[OK] Compiler: %s", info.CompilerVersion)
	log.Printf("[OK] Optimization: %s", info.OptimizationUsed)
	log.Printf("[OK] Runs: %s", info.Runs)
	log.Printf("[OK] Source code length: %d chars", len(info.SourceCode))

	// Test GetABI
	log.Printf("\n[TEST] GetABI")
	abiResp, err := client.GetABI(ctx, testAddress)
	if err != nil {
		log.Printf("[FAIL] %v", err)
		return err
	}

	log.Printf("[OK] ABI length: %d chars", len(abiResp.Result))

	log.Printf("\n[OK] API connection successful")
	return nil
}
