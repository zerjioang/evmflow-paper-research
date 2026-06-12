package etherscan

import (
	"context"
	"encoding/json"
	"fmt"
	"log"
	"strconv"
	"strings"
	"time"

	"github.com/evmflow-security/etherscan-go/internal/storage"
)

// Downloader orchestrates fetching contracts from Etherscan and persisting to disk.
type Downloader struct {
	client  *Client
	stateDB *storage.StateDB
	dataDir string
	chain   string
}

// NewDownloader creates a Downloader.
func NewDownloader(client *Client, stateDB *storage.StateDB, dataDir, chain string) *Downloader {
	return &Downloader{
		client:  client,
		stateDB: stateDB,
		dataDir: dataDir,
		chain:   chain,
	}
}

// getSourceCodeWithRetry fetches source code with exponential backoff retry.
// Retries up to 5 times with delays: 1s, 2s, 4s, 8s, 16s before giving up.
func (d *Downloader) getSourceCodeWithRetry(ctx context.Context, address string) (*SourceCodeResponse, error) {
	maxAttempts := 5
	baseDelay := time.Second

	var lastErr error
	for attempt := 0; attempt < maxAttempts; attempt++ {
		resp, err := d.client.GetSourceCode(ctx, address)
		if err == nil {
			return resp, nil
		}

		lastErr = err
		if attempt < maxAttempts-1 {
			delay := baseDelay * time.Duration(1<<uint(attempt)) // 1s, 2s, 4s, 8s, 16s
			log.Printf("[RETRY] GetSourceCode %s attempt %d/%d, retrying in %v: %v", address, attempt+1, maxAttempts, delay, err)
			time.Sleep(delay)
		}
	}

	return nil, fmt.Errorf("GetSourceCode %s failed after %d attempts: %w", address, maxAttempts, lastErr)
}

// Sync downloads all newly verified contracts for the chain.
// Deprecated: Use SyncFromVerifiedContractsPage instead.
func (d *Downloader) Sync(ctx context.Context) (int, error) {
	page := 1
	const pageSize = 100
	downloaded := 0

	for {
		select {
		case <-ctx.Done():
			return downloaded, ctx.Err()
		default:
		}

		contracts, err := d.client.GetContractList(ctx, page, pageSize)
		if err != nil {
			return downloaded, fmt.Errorf("list contracts page %d: %w", page, err)
		}

		if len(contracts.Result) == 0 {
			break
		}

		for _, item := range contracts.Result {
			if err := d.downloadContract(ctx, item); err != nil {
				log.Printf("[WARN] download %s: %v", item.Address, err)
				continue
			}
			downloaded++
		}

		log.Printf("[INFO] page %d complete: %d contracts synced so far", page, downloaded)
		page++

		if len(contracts.Result) < pageSize {
			break
		}
	}

	return downloaded, nil
}

// SyncFromHTML parses a local Etherscan verified contracts HTML file and downloads contracts.
func (d *Downloader) SyncFromHTML(ctx context.Context, htmlPath string) (int, error) {
	scraped, err := ParseVerifiedContractsHTML(htmlPath)
	if err != nil {
		return 0, fmt.Errorf("parse verified contracts HTML: %w", err)
	}

	log.Printf("[INFO] parsed %d contracts from %s", len(scraped), htmlPath)
	return d.syncFromScraped(ctx, scraped)
}

// SyncFromCSV loads contracts from a CSV file and downloads them.
func (d *Downloader) SyncFromCSV(ctx context.Context, csvPath string) (int, error) {
	contracts, err := LoadContractsFromCSV(csvPath)
	if err != nil {
		return 0, fmt.Errorf("load verified contracts CSV: %w", err)
	}

	log.Printf("[INFO] loaded %d contracts from %s", len(contracts), csvPath)
	return d.syncFromScraped(ctx, contracts)
}

func (d *Downloader) syncFromScraped(ctx context.Context, contracts []ScrapedContract) (int, error) {
	downloaded := 0

	for _, sc := range contracts {
		select {
		case <-ctx.Done():
			return downloaded, ctx.Err()
		default:
		}

		if err := d.downloadContractFromScraped(ctx, sc); err != nil {
			log.Printf("[WARN] download %s: %v", sc.Address, err)
			continue
		}
		downloaded++
	}

	return downloaded, nil
}

func (d *Downloader) downloadContractFromScraped(ctx context.Context, sc ScrapedContract) error {
	address := sc.Address

	log.Printf("[INFO] downloading %s", address)
	srcResp, err := d.getSourceCodeWithRetry(ctx, address)
	if err != nil {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("get source: %w", err)
	}

	if len(srcResp.Result) == 0 {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("empty source result")
	}

	info := srcResp.Result[0]
	abiResp := info.ABI

	sourceFiles, compilerSettings, decodedSource := extractSourceFilesAndSettings(info.SourceCode)

	if len(sourceFiles) == 1 && compilerSettings == nil {
		log.Printf("[DEBUG] %s: extraction failed, storing as single contract.sol. SourceCode length: %d, starts with: %.50s",
			address, len(info.SourceCode), info.SourceCode)
	} else {
		log.Printf("[DEBUG] %s: extracted %d files, compiler settings: %v", address, len(sourceFiles), compilerSettings != nil)
	}

	opt, _ := strconv.Atoi(info.OptimizationUsed)
	runs, _ := strconv.Atoi(info.Runs)
	isProxy := info.Proxy == "1" || strings.EqualFold(info.Proxy, "true")
	creationBytecode := ""
	deployedBytecode := ""
	bcHash := storage.HashBytecode(deployedBytecode)

	meta := &storage.Metadata{
		Chain:                d.chain,
		Address:              address,
		ContractName:         sc.Name,
		CompilerVersion:      sc.CompilerVersion,
		OptimizationUsed:     opt == 1,
		Runs:                 runs,
		EVMVersion:           info.EVMVersion,
		LicenseType:          sc.License,
		ConstructorArguments: info.ConstructorArguments,
		Proxy:                isProxy,
		Implementation:       info.Implementation,
		CreationTxHash:       "",
		BytecodeHash:         bcHash,
		SourceFiles:          sourceFileNames(sourceFiles),
		DownloadedAt:         time.Now().UTC().Format(time.RFC3339),
	}

	if err := storage.WriteContractMetadata(d.dataDir, d.chain, address, meta); err != nil {
		return fmt.Errorf("write metadata: %w", err)
	}

	// Always save standard-input.json for analyze command
	if err := storage.WriteStandardInput(d.dataDir, d.chain, address, []byte(decodedSource)); err != nil {
		return fmt.Errorf("write standard input: %w", err)
	}

	if len(sourceFiles) > 0 {
		if err := storage.WriteSourceFiles(d.dataDir, d.chain, address, sourceFiles); err != nil {
			return fmt.Errorf("write source files: %w", err)
		}
	}
	if compilerSettings != nil {
		if err := storage.WriteJSON(d.dataDir, d.chain, address, "compiler-settings.json", compilerSettings); err != nil {
			return fmt.Errorf("write compiler settings: %w", err)
		}
	}
	if abiResp != "" {
		if err := storage.WriteABI(d.dataDir, d.chain, address, abiResp); err != nil {
			return fmt.Errorf("write ABI: %w", err)
		}
	}
	if err := storage.WriteBytecode(d.dataDir, d.chain, address, creationBytecode, deployedBytecode); err != nil {
		return fmt.Errorf("write bytecode: %w", err)
	}

	cs := storage.ContractState{
		Chain:           d.chain,
		Address:         address,
		ContractName:    sc.Name,
		CompilerVersion: sc.CompilerVersion,
		Optimization:    opt,
		Runs:            runs,
		EVMVersion:      info.EVMVersion,
		LicenseType:     sc.License,
		Proxy:           boolToInt(isProxy),
		Implementation:  info.Implementation,
		Downloaded:      1,
		BytecodeHash:    bcHash,
	}
	return d.stateDB.UpsertContract(cs)
}

func (d *Downloader) downloadContract(ctx context.Context, item ContractListItem) error {
	address := strings.ToLower(item.Address)

	srcResp, err := d.getSourceCodeWithRetry(ctx, address)
	if err != nil {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("get source: %w", err)
	}

	if len(srcResp.Result) == 0 {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("empty source result")
	}

	info := srcResp.Result[0]

	abiResp, err := d.client.GetABI(ctx, address)
	if err != nil {
		log.Printf("[WARN] ABI fetch for %s: %v", address, err)
	}

	sourceFiles, compilerSettings, decodedSource := extractSourceFilesAndSettings(info.SourceCode)

	opt, _ := strconv.Atoi(info.OptimizationUsed)
	runs, _ := strconv.Atoi(info.Runs)
	isProxy := info.Proxy == "1" || strings.EqualFold(info.Proxy, "true")
	creationBytecode := ""
	deployedBytecode := ""
	bcHash := storage.HashBytecode(deployedBytecode)

	meta := &storage.Metadata{
		Chain:                d.chain,
		Address:              address,
		ContractName:         info.ContractName,
		CompilerVersion:      info.CompilerVersion,
		OptimizationUsed:     opt == 1,
		Runs:                 runs,
		EVMVersion:           info.EVMVersion,
		LicenseType:          info.LicenseType,
		ConstructorArguments: info.ConstructorArguments,
		Proxy:                isProxy,
		Implementation:       info.Implementation,
		CreationTxHash:       item.TxHash,
		BytecodeHash:         bcHash,
		SourceFiles:          sourceFileNames(sourceFiles),
		DownloadedAt:         time.Now().UTC().Format(time.RFC3339),
	}

	if err := storage.WriteContractMetadata(d.dataDir, d.chain, address, meta); err != nil {
		return fmt.Errorf("write metadata: %w", err)
	}

	// Always save standard-input.json for analyze command
	if err := storage.WriteStandardInput(d.dataDir, d.chain, address, []byte(decodedSource)); err != nil {
		return fmt.Errorf("write standard input: %w", err)
	}

	if len(sourceFiles) > 0 {
		if err := storage.WriteSourceFiles(d.dataDir, d.chain, address, sourceFiles); err != nil {
			return fmt.Errorf("write source files: %w", err)
		}
	}
	if compilerSettings != nil {
		if err := storage.WriteJSON(d.dataDir, d.chain, address, "compiler-settings.json", compilerSettings); err != nil {
			return fmt.Errorf("write compiler settings: %w", err)
		}
	}
	if abiResp != nil {
		if err := storage.WriteABI(d.dataDir, d.chain, address, abiResp.Result); err != nil {
			return fmt.Errorf("write ABI: %w", err)
		}
	}
	if err := storage.WriteBytecode(d.dataDir, d.chain, address, creationBytecode, deployedBytecode); err != nil {
		return fmt.Errorf("write bytecode: %w", err)
	}

	cs := storage.ContractState{
		Chain:           d.chain,
		Address:         address,
		ContractName:    info.ContractName,
		CompilerVersion: info.CompilerVersion,
		Optimization:    opt,
		Runs:            runs,
		EVMVersion:      info.EVMVersion,
		LicenseType:     info.LicenseType,
		Proxy:           boolToInt(isProxy),
		Implementation:  info.Implementation,
		Downloaded:      1,
		BytecodeHash:    bcHash,
	}
	return d.stateDB.UpsertContract(cs)
}

// extractSourceFilesAndSettings parses source code and extracts files and compiler settings.
// For standard JSON input, preserves full file paths and extracts settings.
// For raw Solidity, returns single contract.sol file.
// Returns: (sourceFiles, compilerSettings, decodedSource)
func extractSourceFilesAndSettings(sourceCode string) (map[string]string, map[string]interface{}, string) {
	sourceCode = strings.TrimSpace(sourceCode)

	// Handle double-encoded JSON (Etherscan sometimes returns JSON string within string)
	decoded := sourceCode

	if strings.HasPrefix(sourceCode, "{{") {
		decoded = decoded[1:]
	}

	if strings.HasSuffix(sourceCode, "}}") {
		decoded = decoded[0 : len(decoded)-1]
	}

	// First attempt: unmarshal as string
	var stringDecoded string
	if err := json.Unmarshal([]byte(sourceCode), &stringDecoded); err == nil && stringDecoded != "" {
		// Successfully got a string, try using that as the JSON
		decoded = stringDecoded
	}

	// Parse as map using structured decoding
	var parsed map[string]interface{}
	if err := json.Unmarshal([]byte(decoded), &parsed); err != nil {
		// Not JSON, treat as raw Solidity
		return map[string]string{"contract.sol": sourceCode}, nil, sourceCode
	}

	// Check if it's standard JSON format (has "language" field)
	if _, hasLanguage := parsed["language"]; !hasLanguage {
		// Not standard JSON format, treat as raw Solidity
		return map[string]string{"contract.sol": sourceCode}, nil, sourceCode
	}

	files := make(map[string]string)

	// Extract source files with full paths
	// Be defensive about type assertions since sources could be structured differently
	if sourcesRaw, hasSources := parsed["sources"]; hasSources && sourcesRaw != nil {
		// Try to marshal/unmarshal to normalize the type
		sourcesBytes, _ := json.Marshal(sourcesRaw)
		var sources map[string]interface{}
		if err := json.Unmarshal(sourcesBytes, &sources); err == nil && len(sources) > 0 {
			for name, srcDataRaw := range sources {
				// Marshal and unmarshal each source to normalize type
				srcBytes, _ := json.Marshal(srcDataRaw)
				var srcMap map[string]interface{}
				if err := json.Unmarshal(srcBytes, &srcMap); err == nil {
					if contentRaw, hasContent := srcMap["content"]; hasContent {
						// Extract content, handling both direct string and nested cases
						if content, ok := contentRaw.(string); ok {
							files[name] = content // Keep full path
						}
					}
				}
			}
		}
	}

	// Only return extracted files if we successfully extracted sources
	if len(files) > 0 {
		// Extract compiler settings
		var settings map[string]interface{}
		if settingsObj, ok := parsed["settings"]; ok {
			// Normalize settings through marshal/unmarshal
			settingsBytes, _ := json.Marshal(settingsObj)
			json.Unmarshal(settingsBytes, &settings)
		}
		return files, settings, decoded
	}

	// If no sources extracted, treat entire content as raw Solidity
	return map[string]string{"contract.sol": sourceCode}, nil, sourceCode
}

func filepathBase(name string) string {
	parts := strings.Split(name, "/")
	return parts[len(parts)-1]
}

func sourceFileNames(files map[string]string) []string {
	names := make([]string, 0, len(files))
	for name := range files {
		names = append(names, name)
	}
	return names
}

// DownloadByAddress downloads bytecode (and optionally source) for a single contract address.
// withSource: if true, also fetch verified source code/ABI; minimizes API calls otherwise.
func (d *Downloader) DownloadByAddress(ctx context.Context, address string, withSource bool) error {
	address = strings.ToLower(address)

	// Check if already downloaded
	existing, err := d.stateDB.GetContract(d.chain, address)
	if err != nil {
		return fmt.Errorf("check contract state: %w", err)
	}
	if existing != nil && existing.Downloaded == 1 {
		log.Printf("[INFO] skipping %s (already downloaded)", address)
		return nil
	}

	log.Printf("[INFO] downloading %s", address)

	var sourceFiles map[string]string
	var compilerSettings map[string]interface{}
	var abiResp string
	var contractInfo *ContractInfo

	// Fetch source if requested
	if withSource {
		srcResp, err := d.getSourceCodeWithRetry(ctx, address)
		if err != nil {
			_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
			return fmt.Errorf("get source: %w", err)
		}

		if len(srcResp.Result) > 0 {
			contractInfo = &srcResp.Result[0]
			sourceFiles, compilerSettings, _ = extractSourceFilesAndSettings(contractInfo.SourceCode)

			// If verified, save source files and skip bytecode download (use compiled bytecode later)
			if contractInfo.SourceCode != "" {
				abiResp = contractInfo.ABI

				if len(sourceFiles) > 0 {
					if err := storage.WriteSourceFiles(d.dataDir, d.chain, address, sourceFiles); err != nil {
						return fmt.Errorf("write source files: %w", err)
					}
				}

				if compilerSettings != nil {
					if err := storage.WriteJSON(d.dataDir, d.chain, address, "compiler-settings.json", compilerSettings); err != nil {
						return fmt.Errorf("write compiler settings: %w", err)
					}
				}

				if abiResp != "" {
					if err := storage.WriteABI(d.dataDir, d.chain, address, abiResp); err != nil {
						return fmt.Errorf("write ABI: %w", err)
					}
				}

				// Save metadata for verified contract
				opt, _ := strconv.Atoi(contractInfo.OptimizationUsed)
				runs, _ := strconv.Atoi(contractInfo.Runs)
				isProxy := contractInfo.Proxy == "1" || strings.EqualFold(contractInfo.Proxy, "true")
				deployedBytecode := ""
				bcHash := storage.HashBytecode(deployedBytecode)

				meta := &storage.Metadata{
					Chain:                d.chain,
					Address:              address,
					ContractName:         contractInfo.ContractName,
					CompilerVersion:      contractInfo.CompilerVersion,
					OptimizationUsed:     opt == 1,
					Runs:                 runs,
					EVMVersion:           contractInfo.EVMVersion,
					LicenseType:          contractInfo.LicenseType,
					ConstructorArguments: contractInfo.ConstructorArguments,
					Proxy:                isProxy,
					Implementation:       contractInfo.Implementation,
					BytecodeHash:         bcHash,
					SourceFiles:          sourceFileNames(sourceFiles),
					DownloadedAt:         time.Now().UTC().Format(time.RFC3339),
				}

				if err := storage.WriteContractMetadata(d.dataDir, d.chain, address, meta); err != nil {
					return fmt.Errorf("write metadata: %w", err)
				}

				if contractInfo.SourceCode != "" {
					if err := storage.WriteStandardInput(d.dataDir, d.chain, address, []byte(contractInfo.SourceCode)); err != nil {
						return fmt.Errorf("write standard input: %w", err)
					}
				}

				cs := storage.ContractState{
					Chain:           d.chain,
					Address:         address,
					ContractName:    contractInfo.ContractName,
					CompilerVersion: contractInfo.CompilerVersion,
					Optimization:    opt,
					Runs:            runs,
					EVMVersion:      contractInfo.EVMVersion,
					LicenseType:     contractInfo.LicenseType,
					Proxy:           boolToInt(isProxy),
					Implementation:  contractInfo.Implementation,
					Downloaded:      1,
					BytecodeHash:    bcHash,
				}
				return d.stateDB.UpsertContract(cs)
			}
			// If not verified (SourceCode == ""), fall through to bytecode-only download
		}
	}

	// Fetch deployed bytecode
	bytecodeResp, err := d.GetDeployedBytecodeWithRetry(ctx, address)
	if err != nil {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("get bytecode: %w", err)
	}

	if bytecodeResp == "" {
		_ = d.stateDB.MarkFailed(d.chain, address, "downloaded")
		return fmt.Errorf("no bytecode found for %s", address)
	}

	// Store bytecode
	if err := storage.WriteBytecode(d.dataDir, d.chain, address, "", bytecodeResp); err != nil {
		return fmt.Errorf("write bytecode: %w", err)
	}

	// Basic metadata for bytecode-only contracts
	bcHash := storage.HashBytecode(bytecodeResp)
	meta := &storage.Metadata{
		Chain:        d.chain,
		Address:      address,
		BytecodeHash: bcHash,
		DownloadedAt: time.Now().UTC().Format(time.RFC3339),
	}
	if err := storage.WriteContractMetadata(d.dataDir, d.chain, address, meta); err != nil {
		return fmt.Errorf("write metadata: %w", err)
	}

	cs := storage.ContractState{
		Chain:        d.chain,
		Address:      address,
		Downloaded:   1,
		BytecodeHash: bcHash,
	}
	return d.stateDB.UpsertContract(cs)
}

// GetDeployedBytecodeWithRetry fetches deployed bytecode with exponential backoff retry.
func (d *Downloader) GetDeployedBytecodeWithRetry(ctx context.Context, address string) (string, error) {
	maxAttempts := 5
	baseDelay := time.Second

	var lastErr error
	for attempt := 0; attempt < maxAttempts; attempt++ {
		bc, err := d.client.GetDeployedBytecode(ctx, address)
		if err == nil {
			return bc, nil
		}

		lastErr = err
		if attempt < maxAttempts-1 {
			delay := baseDelay * time.Duration(1<<uint(attempt))
			log.Printf("[RETRY] GetDeployedBytecode %s attempt %d/%d, retrying in %v: %v", address, attempt+1, maxAttempts, delay, err)
			time.Sleep(delay)
		}
	}

	return "", fmt.Errorf("GetDeployedBytecode %s failed after %d attempts: %w", address, maxAttempts, lastErr)
}

func boolToInt(b bool) int {
	if b {
		return 1
	}
	return 0
}
