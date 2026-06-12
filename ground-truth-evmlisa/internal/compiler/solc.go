package compiler

import (
	"bytes"
	"encoding/json"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
)

// AsmOp represents a single opcode entry in the solc --asm-json output.
type AsmOp struct {
	Begin    int    `json:"begin"`
	End      int    `json:"end"`
	Name     string `json:"name"`
	Source   int    `json:"source"`
	Value    string `json:"value,omitempty"`
	JumpType string `json:"jumpType,omitempty"`
}

// AsmContract holds the asm-json output for a single contract.
type AsmContract struct {
	// .code is the top-level opcode array
	Code []AsmOp `json:".code"`
}

// AsmOutput is the top-level asm-json output structure.
// Can be either nested (files -> contracts) or flat (single contract when invoked with file args).
type AsmOutput map[string]map[string]AsmContract

// AsmRawOutput handles the flat structure output by `solc --asm-json file.sol`
type AsmRawOutput map[string]interface{}

// ArtifactsOutput is the top-level standard-json compilation output.
type ArtifactsOutput struct {
	Errors    []CompilerError                  `json:"errors,omitempty"`
	Contracts map[string]map[string]Contract   `json:"contracts,omitempty"`
}

// CompilerError is a single error or warning from the compiler.
type CompilerError struct {
	Severity         string `json:"severity"`
	Type             string `json:"type"`
	FormattedMessage string `json:"formattedMessage"`
}

// Contract holds compiled artifact data for one contract.
type Contract struct {
	ABI json.RawMessage `json:"abi,omitempty"`
	EVM EVMArtifacts    `json:"evm,omitempty"`
}

// EVMArtifacts holds EVM bytecode output.
type EVMArtifacts struct {
	Bytecode struct {
		Object string `json:"object"`
	} `json:"bytecode"`
	DeployedBytecode struct {
		Object string `json:"object"`
	} `json:"deployedBytecode"`
}

// CompileStandardJSON compiles a contract using standard JSON input.
// Reads standard-input.json from the contract directory, writes artifacts.json.
// Falls back to file-based compilation if --standard-json is unsupported (solc < 0.3.6).
func CompileStandardJSON(dataDir, chain, address, solcBin string) (*ArtifactsOutput, error) {
	contractDir := ContractDir(dataDir, chain, address)
	inputPath := filepath.Join(contractDir, "standard-input.json")
	outputPath := filepath.Join(CompilationDir(dataDir, chain, address), "artifacts.json")

	input, err := os.ReadFile(inputPath)
	if err != nil {
		return nil, fmt.Errorf("read standard-input.json: %w", err)
	}

	if err := os.MkdirAll(CompilationDir(dataDir, chain, address), 0755); err != nil {
		return nil, err
	}

	// Try --standard-json first, with pragma relaxation if needed
	out, err := runStandardJSON(solcBin, input)
	if err != nil {
		if strings.Contains(err.Error(), "unrecognised option") {
			out, err = compileLegacy(solcBin, input, contractDir)
		} else if strings.Contains(err.Error(), "requires different compiler version") {
			out, err = retryWithRelaxedPragma(solcBin, input)
		}
	}
	// solc exits 0 even on pragma errors — check output for the error pattern
	if err == nil && strings.Contains(string(out), "requires different compiler version") {
		out, err = retryWithRelaxedPragma(solcBin, input)
	}
	if err != nil {
		return nil, err
	}

	if err := os.WriteFile(outputPath, out, 0644); err != nil {
		return nil, fmt.Errorf("write artifacts.json: %w", err)
	}

	var artifacts ArtifactsOutput
	if err := json.Unmarshal(out, &artifacts); err != nil {
		return nil, fmt.Errorf("unmarshal artifacts.json: %w", err)
	}
	return &artifacts, nil
}

func runStandardJSON(solcBin string, input []byte) ([]byte, error) {
	cmd := exec.Command(solcBin, "--standard-json")
	cmd.Stdin = bytes.NewReader(input)
	out, err := cmd.Output()
	if err != nil {
		if ee, ok := err.(*exec.ExitError); ok {
			return nil, fmt.Errorf("solc --standard-json exit %d: %s", ee.ExitCode(), string(ee.Stderr))
		}
		return nil, fmt.Errorf("solc --standard-json: %w", err)
	}
	return out, nil
}

// compileLegacy compiles using file-based --bin --abi for solc versions without --standard-json.
func compileLegacy(solcBin string, input []byte, workDir string) ([]byte, error) {
	// Parse standard-input.json to extract sources
	var stdInput struct {
		Language string `json:"language"`
		Sources  map[string]struct {
			Content string `json:"content"`
		} `json:"sources"`
	}
	if err := json.Unmarshal(input, &stdInput); err != nil {
		return nil, fmt.Errorf("parse standard-input for legacy fallback: %w", err)
	}

	// Write sources to temp directory
	tmpDir, err := os.MkdirTemp("", "solc-legacy-*")
	if err != nil {
		return nil, fmt.Errorf("create temp dir: %w", err)
	}
	defer os.RemoveAll(tmpDir)

	var sourceFiles []string
	for name, src := range stdInput.Sources {
		// Use last path component as filename
		baseName := filepath.Base(name)
		fullPath := filepath.Join(tmpDir, baseName)
		if err := os.WriteFile(fullPath, []byte(src.Content), 0644); err != nil {
			return nil, fmt.Errorf("write source %s: %w", name, err)
		}
		sourceFiles = append(sourceFiles, fullPath)
	}

	if len(sourceFiles) == 0 {
		return nil, fmt.Errorf("no sources found in standard-input.json for legacy compilation")
	}

	// Compile with --combined-json bin,bin-runtime,abi
	args := []string{"--combined-json", "bin,bin-runtime,abi", "-o", tmpDir}
	args = append(args, sourceFiles...)

	cmd := exec.Command(solcBin, args...)
	legacyOut, err := cmd.Output()
	if err != nil {
		if ee, ok := err.(*exec.ExitError); ok {
			return nil, fmt.Errorf("solc legacy compile exit %d: %s", ee.ExitCode(), string(ee.Stderr))
		}
		return nil, fmt.Errorf("solc legacy compile: %w", err)
	}

	// Translate combined-json output to artifacts.json format
	return translateCombinedJSON(legacyOut)
}

// translateCombinedJSON converts solc --combined-json output to standard-json artifacts format.
func translateCombinedJSON(combinedOut []byte) ([]byte, error) {
	var combined struct {
		Contracts map[string]struct {
			Bin         string `json:"bin"`
			BinRuntime  string `json:"bin-runtime"`
			Abi         string `json:"abi"`
		} `json:"contracts"`
		Version string `json:"version"`
	}
	if err := json.Unmarshal(combinedOut, &combined); err != nil {
		return nil, fmt.Errorf("unmarshal combined-json: %w", err)
	}

	// Build standard-json artifacts format
	artifacts := ArtifactsOutput{
		Contracts: make(map[string]map[string]Contract),
	}

	for combinedName, c := range combined.Contracts {
		// combinedName format: "file.sol:ContractName"
		parts := strings.SplitN(combinedName, ":", 2)
		fileName, contractName := parts[0], parts[0]
		if len(parts) == 2 {
			contractName = parts[1]
		}

		if _, ok := artifacts.Contracts[fileName]; !ok {
			artifacts.Contracts[fileName] = make(map[string]Contract)
		}

		var abi json.RawMessage
		if c.Abi != "" {
			abi = json.RawMessage(c.Abi)
		}

		artifacts.Contracts[fileName][contractName] = Contract{
			ABI: abi,
			EVM: EVMArtifacts{
				Bytecode: struct {
					Object string `json:"object"`
				}{Object: "0x" + c.Bin},
				DeployedBytecode: struct {
					Object string `json:"object"`
				}{Object: "0x" + c.BinRuntime},
			},
		}
	}

	return json.Marshal(artifacts)
}

// CompileAsmJSON compiles a contract using --asm-json to extract opcode arrays.
// Reads source files from the contract directory, outputs asm.json.
func CompileAsmJSON(dataDir, chain, address, solcBin string) (AsmOutput, error) {
	contractPath := filepath.Join(dataDir, chain, strings.ToLower(address))
	sourceDir := filepath.Join(contractPath, "source")
	compilationDir := filepath.Join(contractPath, "compilation")
	outputPath := filepath.Join(compilationDir, "asm.json")

	if err := os.MkdirAll(compilationDir, 0755); err != nil {
		return nil, err
	}

	// Find all .sol files in the source directory
	var solFiles []string
	entries, err := os.ReadDir(sourceDir)
	if err != nil {
		return nil, fmt.Errorf("read source dir: %w", err)
	}

	for _, e := range entries {
		if !e.IsDir() && strings.HasSuffix(e.Name(), ".sol") {
			solFiles = append(solFiles, filepath.Join(sourceDir, e.Name()))
		}
	}

	if len(solFiles) == 0 {
		return nil, fmt.Errorf("no .sol files found in %s", sourceDir)
	}

	// --no-cbor-metadata flag only available in solc >= 0.8.0
	// Try with flag first, fallback without if unsupported
	args := []string{"--asm-json", "--no-cbor-metadata"}
	args = append(args, solFiles...)
	asmOut, err := tryCompileAsmJSON(solcBin, args, outputPath)
	if err != nil && strings.Contains(err.Error(), "unrecognised option '--no-cbor-metadata'") {
		// Retry without the flag for older solc versions
		args = []string{"--asm-json"}
		args = append(args, solFiles...)
		asmOut, err = tryCompileAsmJSON(solcBin, args, outputPath)
	}
	return asmOut, err
}

func tryCompileAsmJSON(solcBin string, args []string, outputPath string) (AsmOutput, error) {

	cmd := exec.Command(solcBin, args...)
	out, err := cmd.Output()
	if err != nil {
		var exitErr *exec.ExitError
		if ee, ok := err.(*exec.ExitError); ok {
			exitErr = ee
			return nil, fmt.Errorf("solc --asm-json exit %d: %s", exitErr.ExitCode(), string(exitErr.Stderr))
		}
		return nil, fmt.Errorf("solc --asm-json: %w", err)
	}

	if err := os.WriteFile(outputPath, out, 0644); err != nil {
		return nil, fmt.Errorf("write asm.json: %w", err)
	}

	// Extract JSON from the output (solc may prepend warnings/text before JSON)
	outStr := string(out)
	jsonStart := strings.Index(outStr, "{")
	if jsonStart == -1 {
		return nil, fmt.Errorf("no JSON found in solc --asm-json output")
	}
	jsonBytes := []byte(outStr[jsonStart:])

	// When solc --asm-json is called with file args (not stdin), it outputs a flat structure
	// with ".code", ".data", "sourceList" at the root level.
	// We need to wrap it in the expected nested structure.
	var rawOut AsmRawOutput
	if err := json.Unmarshal(jsonBytes, &rawOut); err != nil {
		return nil, fmt.Errorf("unmarshal asm-json raw: %w", err)
	}

	// Reconstruct as nested AsmOutput: map[sourceFile]map[contractName]AsmContract
	asmOut := make(AsmOutput)

	// Extract the .code array (main contract)
	if codeRaw, ok := rawOut[".code"]; ok {
		var code []AsmOp
		codeBytes, _ := json.Marshal(codeRaw)
		if err := json.Unmarshal(codeBytes, &code); err != nil {
			return nil, fmt.Errorf("unmarshal code array: %w", err)
		}

		contracts := make(map[string]AsmContract)
		contracts["contract"] = AsmContract{Code: code}
		asmOut["contract.sol"] = contracts
	}

	// Extract nested contracts from .data if present
	if dataRaw, ok := rawOut[".data"]; ok && dataRaw != nil {
		dataMap, ok := dataRaw.(map[string]interface{})
		if ok {
			for idx, contractDataRaw := range dataMap {
				var contractCode []AsmOp
				contractBytes, _ := json.Marshal(contractDataRaw)
				if err := json.Unmarshal(contractBytes, &contractCode); err == nil {
					contracts := asmOut["contract.sol"]
					if contracts == nil {
						contracts = make(map[string]AsmContract)
						asmOut["contract.sol"] = contracts
					}
					contracts[fmt.Sprintf("contract_%s", idx)] = AsmContract{Code: contractCode}
				}
			}
		}
	}

	return asmOut, nil
}

// retryWithRelaxedPragma detects the actual solc version and retries compilation
// with relaxed pragma constraints.
func retryWithRelaxedPragma(solcBin string, input []byte) ([]byte, error) {
	solcVersion, err := VersionFromBinary(solcBin)
	if err != nil {
		return nil, fmt.Errorf("detect solc version for pragma relaxation: %w", err)
	}
	relaxedInput := relaxPragma(input, solcVersion)
	return runStandardJSON(solcBin, relaxedInput)
}

// relaxPragma replaces restrictive pragma statements with a permissive one matching solcVersion.
// Example: "pragma solidity ^0.4.24;" → "pragma solidity >=0.4.24 <0.8.35;"
func relaxPragma(input []byte, solcVersion string) []byte {
	// Parse, modify source content, re-serialize
	var stdInput struct {
		Language string `json:"language"`
		Sources  map[string]struct {
			Content string `json:"content"`
		} `json:"sources"`
		Settings map[string]interface{} `json:"settings"`
	}
	if err := json.Unmarshal(input, &stdInput); err != nil {
		return input
	}

	for name, src := range stdInput.Sources {
		src.Content = relaxPragmaInSource(src.Content, solcVersion)
		stdInput.Sources[name] = src
	}

	result, err := json.Marshal(stdInput)
	if err != nil {
		return input
	}
	return result
}

// relaxPragmaInSource replaces all pragma solidity statements with a version range
// that includes both the original minimum and the actual solc version.
func relaxPragmaInSource(source string, solcVersion string) string {
	lines := strings.Split(source, "\n")
	var result []string

	for _, line := range lines {
		trimmed := strings.TrimSpace(line)
		if strings.HasPrefix(trimmed, "pragma ") && strings.Contains(trimmed, "solidity") {
			// Extract the minimum version from the original pragma
			minVersion := extractMinVersionFromPragma(trimmed)
			if minVersion == "" {
				minVersion = "0.4.0"
			}
			// Create a permissive range: >=original_min <solcVersion+1
			nextMinor := bumpMinor(solcVersion)
			relaxed := fmt.Sprintf("pragma solidity >=%s <%s;", minVersion, nextMinor)
			result = append(result, relaxed)
		} else {
			result = append(result, line)
		}
	}

	return strings.Join(result, "\n")
}

// extractMinVersionFromPragma tries to extract a minimum version from a pragma statement.
func extractMinVersionFromPragma(pragma string) string {
	re := regexp.MustCompile(`(\d+\.\d+\.\d+)`)
	matches := re.FindAllString(pragma, -1)
	if len(matches) > 0 {
		return matches[0]
	}
	return ""
}

// bumpMinor increments the minor version: "0.8.34" → "0.8.35"
func bumpMinor(version string) string {
	parts := strings.Split(version, ".")
	if len(parts) != 3 {
		return version
	}
	var major, minor, patch int
	fmt.Sscanf(parts[0], "%d", &major)
	fmt.Sscanf(parts[1], "%d", &minor)
	fmt.Sscanf(parts[2], "%d", &patch)
	minor++
	patch = 0
	return fmt.Sprintf("%d.%d.%d", major, minor, patch)
}

// HasCompilationErrors returns true if the artifacts contain any error-severity entries.
func HasCompilationErrors(artifacts *ArtifactsOutput) bool {
	for _, e := range artifacts.Errors {
		if e.Severity == "error" {
			return true
		}
	}
	return false
}

// CompilationErrors returns all error-severity entries from artifacts.
func CompilationErrors(artifacts *ArtifactsOutput) []CompilerError {
	var errs []CompilerError
	for _, e := range artifacts.Errors {
		if e.Severity == "error" {
			errs = append(errs, e)
		}
	}
	return errs
}

// ExtractPragmaVersion extracts the solidity pragma version constraint from standard-input.json.
// Returns empty string if no pragma found or file cannot be read.
// The returned string is the pragma constraint (e.g., "^0.8.27" or ">=0.8.0 <0.9.0").
func ExtractPragmaVersion(dataDir, chain, address string) string {
	contractDir := filepath.Join(dataDir, chain, address)
	inputPath := filepath.Join(contractDir, "standard-input.json")

	input, err := os.ReadFile(inputPath)
	if err != nil {
		return ""
	}

	var stdInput struct {
		Sources map[string]struct {
			Content string `json:"content"`
		} `json:"sources"`
	}

	if err := json.Unmarshal(input, &stdInput); err != nil {
		return ""
	}

	pragmaRe := regexp.MustCompile(`pragma\s+solidity\s+([^;]+);`)
	versionRe := regexp.MustCompile(`(\d+\.\d+\.\d+)`)

	var maxVersion string

	for _, src := range stdInput.Sources {
		matches := pragmaRe.FindStringSubmatch(src.Content)
		if len(matches) > 1 {
			pragma := matches[1]
			// Extract version numbers from pragma constraint
			versions := versionRe.FindAllString(pragma, -1)
			for _, v := range versions {
				// Keep the highest version found
				if maxVersion == "" || compareVersions(v, maxVersion) > 0 {
					maxVersion = v
				}
			}
		}
	}

	return maxVersion
}

// compareVersions compares two semantic versions.
// Returns: -1 if v1 < v2, 0 if equal, 1 if v1 > v2
func compareVersions(v1, v2 string) int {
	parts1 := strings.Split(v1, ".")
	parts2 := strings.Split(v2, ".")

	for i := 0; i < 3 && i < len(parts1) && i < len(parts2); i++ {
		var n1, n2 int
		fmt.Sscanf(parts1[i], "%d", &n1)
		fmt.Sscanf(parts2[i], "%d", &n2)

		if n1 < n2 {
			return -1
		} else if n1 > n2 {
			return 1
		}
	}
	return 0
}
