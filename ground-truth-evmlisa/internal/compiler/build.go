package compiler

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

// BuildScriptOptions configures the build script generation.
type BuildScriptOptions struct {
	SolcBin         string
	StandardInput   string // path to standard-input.json
	ArtifactsOutput string // path to artifacts.json
	AsmOutput       string // path to asm.json
	WorkDir         string // contract directory
}

// BuildScript generates the content of a shell build script for compiling a contract.
func BuildScript(opts BuildScriptOptions) string {
	var sb strings.Builder
	sb.WriteString("#!/usr/bin/env bash\nset -euo pipefail\n\n")
	sb.WriteString(fmt.Sprintf("SOLC=%q\n", opts.SolcBin))
	sb.WriteString(fmt.Sprintf("STANDARD_INPUT=%q\n", opts.StandardInput))
	sb.WriteString(fmt.Sprintf("ARTIFACTS=%q\n", opts.ArtifactsOutput))
	sb.WriteString(fmt.Sprintf("ASM=%q\n", opts.AsmOutput))
	sb.WriteString("\n")
	sb.WriteString(`echo "[build] compiling with standard JSON..."` + "\n")
	sb.WriteString(`"$SOLC" --standard-json < "$STANDARD_INPUT" > "$ARTIFACTS"` + "\n")
	sb.WriteString(`echo "[build] extracting asm-json..."` + "\n")
	sb.WriteString(`"$SOLC" --asm-json --no-cbor-metadata < "$STANDARD_INPUT" > "$ASM"` + "\n")
	sb.WriteString(`echo "[build] done"` + "\n")
	return sb.String()
}

// WriteBuildScript writes build.sh to the contract's compilation directory.
func WriteBuildScript(dataDir, chain, address, solcBin string) (string, error) {
	compDir := CompilationDir(dataDir, chain, address)
	if err := os.MkdirAll(compDir, 0755); err != nil {
		return "", err
	}

	opts := BuildScriptOptions{
		SolcBin:         solcBin,
		StandardInput:   filepath.Join(ContractDir(dataDir, chain, address), "standard-input.json"),
		ArtifactsOutput: filepath.Join(compDir, "artifacts.json"),
		AsmOutput:       filepath.Join(compDir, "asm.json"),
		WorkDir:         ContractDir(dataDir, chain, address),
	}

	script := BuildScript(opts)
	scriptPath := filepath.Join(compDir, "build.sh")
	if err := os.WriteFile(scriptPath, []byte(script), 0755); err != nil {
		return "", fmt.Errorf("write build.sh: %w", err)
	}
	return scriptPath, nil
}

// ContractDir (re-exported proxy so build.go can call storage paths without import cycle)
// This calls the storage package helpers using path construction only.
func ContractDir(dataDir, chain, address string) string {
	return filepath.Join(dataDir, chain, strings.ToLower(address))
}

// CompilationDir returns the compilation output directory.
func CompilationDir(dataDir, chain, address string) string {
	return filepath.Join(ContractDir(dataDir, chain, address), "compilation")
}
