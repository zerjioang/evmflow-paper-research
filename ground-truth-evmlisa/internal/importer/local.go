package importer

import (
	"encoding/json"
	"fmt"
	"log"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"github.com/evmflow-security/etherscan-go/internal/compiler"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

// ScanSolFiles walks dir recursively and returns all *.sol file paths.
func ScanSolFiles(dir string) ([]string, error) {
	var solFiles []string
	err := filepath.Walk(dir, func(path string, info os.FileInfo, err error) error {
		if err != nil {
			return err
		}
		if !info.IsDir() && strings.HasSuffix(path, ".sol") {
			solFiles = append(solFiles, path)
		}
		return nil
	})
	return solFiles, err
}

// ParsePragmaVersion extracts and normalizes pragma solidity version from raw source.
func ParsePragmaVersion(src string) (string, error) {
	pragmaRe := regexp.MustCompile(`pragma\s+solidity\s+([^;]+);`)
	match := pragmaRe.FindStringSubmatch(src)
	if match == nil {
		return "", fmt.Errorf("no pragma solidity found in source")
	}

	versionStr := strings.TrimSpace(match[1])
	normalized, err := compiler.NormalizeVersion(versionStr)
	if err != nil {
		return "", fmt.Errorf("normalize version %q: %w", versionStr, err)
	}
	return normalized, nil
}

// LocalContractID generates a stable ID from relative file path.
// E.g., "reentrancy/simple_dao.sol" -> "reentrancy_simple_dao"
func LocalContractID(filePath, baseDir string) (string, error) {
	rel, err := filepath.Rel(baseDir, filePath)
	if err != nil {
		return "", err
	}
	// Normalize to forward slashes for cross-platform consistency
	rel = filepath.ToSlash(rel)
	// Remove .sol extension
	rel = strings.TrimSuffix(rel, ".sol")
	// Replace path separators and dots with underscores
	id := strings.ReplaceAll(rel, "/", "_")
	id = strings.ReplaceAll(id, ".", "_")
	return id, nil
}

// BuildStandardInputForFile wraps a single .sol file into solc standard JSON format.
func BuildStandardInputForFile(filePath string) ([]byte, error) {
	src, err := os.ReadFile(filePath)
	if err != nil {
		return nil, fmt.Errorf("read source file: %w", err)
	}

	basename := filepath.Base(filePath)

	stdInput := map[string]interface{}{
		"language": "Solidity",
		"sources": map[string]interface{}{
			basename: map[string]interface{}{
				"content": string(src),
			},
		},
		"settings": map[string]interface{}{
			"outputSelection": map[string]interface{}{
				"*": map[string]interface{}{
					"*": []string{"abi", "evm.bytecode", "evm.deployedBytecode"},
				},
			},
		},
	}

	data, err := json.MarshalIndent(stdInput, "", "  ")
	if err != nil {
		return nil, fmt.Errorf("marshal standard input: %w", err)
	}
	return data, nil
}

// SyncFromLocalDir imports all *.sol files from a directory tree.
func SyncFromLocalDir(dataDir, chain, dir string, stateDB *storage.StateDB) error {
	solFiles, err := ScanSolFiles(dir)
	if err != nil {
		return fmt.Errorf("scan sol files: %w", err)
	}

	if len(solFiles) == 0 {
		return fmt.Errorf("no .sol files found in %s", dir)
	}

	log.Printf("[INFO] found %d .sol files in %s", len(solFiles), dir)

	imported := 0
	for _, filePath := range solFiles {
		if err := importSingleFile(dataDir, chain, filePath, dir, stateDB); err != nil {
			log.Printf("[WARN] import %s: %v", filePath, err)
			continue
		}
		imported++
	}

	log.Printf("[INFO] imported %d contracts from %s", imported, dir)
	return nil
}

func importSingleFile(dataDir, chain, filePath, baseDir string, stateDB *storage.StateDB) error {
	id, err := LocalContractID(filePath, baseDir)
	if err != nil {
		return fmt.Errorf("generate contract ID: %w", err)
	}

	src, err := os.ReadFile(filePath)
	if err != nil {
		return fmt.Errorf("read source: %w", err)
	}

	srcStr := string(src)

	version := "0.8.0"
	if v, err := ParsePragmaVersion(srcStr); err == nil {
		version = v
	} else {
		log.Printf("[DEBUG] %s: no pragma found, defaulting to 0.8.0", id)
	}

	name := strings.TrimSuffix(filepath.Base(filePath), ".sol")

	stdInputBytes, err := BuildStandardInputForFile(filePath)
	if err != nil {
		return fmt.Errorf("build standard input: %w", err)
	}

	if err := storage.WriteStandardInput(dataDir, chain, id, stdInputBytes); err != nil {
		return fmt.Errorf("write standard input: %w", err)
	}

	sourceFiles := map[string]string{name + ".sol": srcStr}
	if err := storage.WriteSourceFiles(dataDir, chain, id, sourceFiles); err != nil {
		return fmt.Errorf("write source files: %w", err)
	}

	meta := &storage.Metadata{
		Chain:            chain,
		Address:          id,
		ContractName:     name,
		CompilerVersion:  version,
		OptimizationUsed: false,
		Runs:             0,
		EVMVersion:       compiler.SupportedEVMVersionForSolc(version),
		LicenseType:      "Unknown",
		SourceFiles:      []string{name + ".sol"},
		DownloadedAt:     time.Now().UTC().Format(time.RFC3339),
	}

	if err := storage.WriteContractMetadata(dataDir, chain, id, meta); err != nil {
		return fmt.Errorf("write metadata: %w", err)
	}

	cs := storage.ContractState{
		Chain:           chain,
		Address:         id,
		ContractName:    name,
		CompilerVersion: version,
		Optimization:    0,
		Runs:            0,
		EVMVersion:      meta.EVMVersion,
		LicenseType:     "Unknown",
		Proxy:           0,
		Implementation:  "",
		Downloaded:      1,
		BytecodeHash:    "",
	}

	if err := stateDB.UpsertContract(cs); err != nil {
		return fmt.Errorf("insert contract state: %w", err)
	}

	log.Printf("[DEBUG] imported contract id=%s from %s version=%s", id, filePath, version)
	return nil
}
