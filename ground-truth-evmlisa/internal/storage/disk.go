package storage

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

// Metadata is the stored per-contract metadata written to metadata.json.
type Metadata struct {
	Chain                string   `json:"chain"`
	Address              string   `json:"address"`
	ContractName         string   `json:"contract_name"`
	CompilerVersion      string   `json:"compiler_version"`
	OptimizationUsed     bool     `json:"optimization_used"`
	Runs                 int      `json:"runs"`
	EVMVersion           string   `json:"evm_version"`
	LicenseType          string   `json:"license_type"`
	ConstructorArguments string   `json:"constructor_arguments"`
	Proxy                bool     `json:"proxy"`
	Implementation       string   `json:"implementation"`
	CreationTxHash       string   `json:"creation_tx_hash"`
	BytecodeHash         string   `json:"bytecode_hash"`
	SourceFiles          []string `json:"source_files"`
	DownloadedAt         string   `json:"downloaded_at"`
}

// ContractDir returns the per-contract directory path.
func ContractDir(dataDir, chain, address string) string {
	return filepath.Join(dataDir, chain, strings.ToLower(address))
}

// SourceDir returns the source file directory for a contract.
func SourceDir(dataDir, chain, address string) string {
	return filepath.Join(ContractDir(dataDir, chain, address), "source")
}

// CompilationDir returns the compilation output directory for a contract.
func CompilationDir(dataDir, chain, address string) string {
	return filepath.Join(ContractDir(dataDir, chain, address), "compilation")
}

// WriteContractMetadata writes metadata.json to the contract directory.
func WriteContractMetadata(dataDir, chain, address string, meta *Metadata) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	return writeJSON(filepath.Join(dir, "metadata.json"), meta)
}

// WriteStandardInput writes the standard-input.json from the Solidity source code.
func WriteStandardInput(dataDir, chain, address string, standardInput json.RawMessage) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(dir, "standard-input.json"), standardInput, 0644)
}

// WriteSourceFiles writes individual .sol files to the source/ directory.
func WriteSourceFiles(dataDir, chain, address string, files map[string]string) error {
	srcDir := SourceDir(dataDir, chain, address)
	if err := os.MkdirAll(srcDir, 0755); err != nil {
		return err
	}
	cleanSrc, err := filepath.Abs(srcDir)
	if err != nil {
		return err
	}
	for name, content := range files {
		if strings.Contains(name, "\x00") {
			return fmt.Errorf("invalid source file name: %q", name)
		}
		full, err := filepath.Abs(filepath.Join(cleanSrc, name))
		if err != nil {
			return err
		}
		if !strings.HasPrefix(full+string(os.PathSeparator), cleanSrc+string(os.PathSeparator)) {
			return fmt.Errorf("unsafe source file path: %s", name)
		}
		if err := os.MkdirAll(filepath.Dir(full), 0755); err != nil {
			return err
		}
		if err := os.WriteFile(full, []byte(content), 0644); err != nil {
			return fmt.Errorf("write %s: %w", name, err)
		}
	}
	return nil
}

// WriteABI writes the ABI JSON to abi.json.
func WriteABI(dataDir, chain, address, abi string) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(dir, "abi.json"), []byte(abi), 0644)
}

// WriteBytecode writes raw bytecode hex strings.
func WriteBytecode(dataDir, chain, address, creationHex, deployedHex string) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	if err := os.WriteFile(filepath.Join(dir, "bytecode.hex"), []byte(creationHex), 0644); err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(dir, "deployed_bytecode.hex"), []byte(deployedHex), 0644)
}

// WriteBuildLog writes compilation output to build.log.
func WriteBuildLog(dataDir, chain, address, output string) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(dir, "build.log"), []byte(output), 0644)
}

// WriteJSON writes the given value as indented JSON to the contract directory.
func WriteJSON(dataDir, chain, address, filename string, v interface{}) error {
	dir := ContractDir(dataDir, chain, address)
	if err := os.MkdirAll(dir, 0755); err != nil {
		return err
	}
	return writeJSON(filepath.Join(dir, filename), v)
}

// ReadJSON reads and unmarshals a JSON file from the contract directory.
func ReadJSON(dataDir, chain, address, filename string, v interface{}) error {
	path := filepath.Join(ContractDir(dataDir, chain, address), filename)
	data, err := os.ReadFile(path)
	if err != nil {
		return fmt.Errorf("read %s: %w", filename, err)
	}
	if err := json.Unmarshal(data, v); err != nil {
		return fmt.Errorf("unmarshal %s: %w", filename, err)
	}
	return nil
}

// HashBytecode returns the SHA-256 hex digest of a bytecode string.
func HashBytecode(bc string) string {
	h := sha256.Sum256([]byte(bc))
	return "sha256:" + hex.EncodeToString(h[:])
}

func writeJSON(path string, v interface{}) error {
	data, err := json.MarshalIndent(v, "", "  ")
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0644)
}

// FileExists returns true if the given file exists in the contract directory.
func FileExists(dataDir, chain, address, filename string) bool {
	path := filepath.Join(ContractDir(dataDir, chain, address), filename)
	_, err := os.Stat(path)
	return err == nil
}

// ListContractDirs returns all contract address directories for a chain.
func ListContractDirs(dataDir, chain string) ([]string, error) {
	chainDir := filepath.Join(dataDir, chain)
	entries, err := os.ReadDir(chainDir)
	if err != nil {
		if os.IsNotExist(err) {
			return nil, nil
		}
		return nil, err
	}
	var dirs []string
	for _, e := range entries {
		if e.IsDir() {
			dirs = append(dirs, e.Name())
		}
	}
	return dirs, nil
}
