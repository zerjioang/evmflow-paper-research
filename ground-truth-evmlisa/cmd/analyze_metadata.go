package cmd

import (
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/compiler"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

// captureCompilationMetadata records compilation inputs and outputs.
func captureCompilationMetadata(dataDir, chainName, address string, artifacts *compiler.ArtifactsOutput, startTime time.Time) error {
	contractDir := filepath.Join(dataDir, chainName, strings.ToLower(address))

	meta := analysis.NewBenchmarkMetadata(chainName)
	meta.Compilation.Input.CompilerVersion = ""
	meta.Compilation.Input.CompilerSource = "solc-select"

	// Read metadata to get compiler version
	var contractMeta storage.Metadata
	if err := storage.ReadJSON(dataDir, chainName, address, "metadata.json", &contractMeta); err == nil {
		meta.Contract.Address = address
		meta.Contract.Name = contractMeta.ContractName
		meta.Compilation.Input.CompilerVersion = contractMeta.CompilerVersion
		meta.Compilation.Input.OptimizationUsed = contractMeta.OptimizationUsed
		meta.Compilation.Input.OptimizationRuns = contractMeta.Runs
		meta.Compilation.Input.EVMVersion = contractMeta.EVMVersion
		meta.Compilation.Input.SourceFiles = contractMeta.SourceFiles
	}

	// Extract bytecode sizes
	for _, contracts := range artifacts.Contracts {
		for _, c := range contracts {
			if c.EVM.Bytecode.Object != "" {
				meta.Compilation.Output.CreationBytecodeLength = len(c.EVM.Bytecode.Object) / 2
			}
			if c.EVM.DeployedBytecode.Object != "" {
				meta.Compilation.Output.RuntimeBytecodeLength = len(c.EVM.DeployedBytecode.Object) / 2
			}
		}
	}

	// Read artifacts file size
	artifactsPath := filepath.Join(contractDir, "compilation", "artifacts.json")
	if info, err := os.Stat(artifactsPath); err == nil {
		meta.Compilation.Output.ArtifactSize = int(info.Size())
	}

	meta.Compilation.Output.CompilationDurationMs = time.Since(startTime).Milliseconds()
	meta.Compilation.Output.Success = true

	return analysis.WriteBenchmarkMetadata(dataDir, chainName, address, meta)
}

// captureEvmLisaMetadata records evmlisa analysis results and configuration.
func captureEvmLisaMetadata(dataDir, chainName, address string, metrics *analysis.EvmLisaDotMetrics, startTime time.Time) error {
	meta, err := analysis.LoadBenchmarkMetadata(dataDir, chainName, address)
	if err != nil {
		meta = analysis.NewBenchmarkMetadata(chainName)
		meta.Contract.Address = address
	}

	meta.EvmLisaConfig.Config.Flags = []string{
		"--show-all-instructions-in-cfg",
		"--paper-stats",
	}
	meta.EvmLisaConfig.DockerImage = "local/evm-lisa:latest"

	// Build CFG metrics directly from DOT-derived counts
	meta.EvmLisaConfig.ConstructorCFG = analysis.CFGMetrics{
		Functions: 1,
		Blocks:    metrics.Constructor.Blocks,
		Edges:     metrics.Constructor.Edges,
	}
	meta.EvmLisaConfig.RuntimeCFG = analysis.CFGMetrics{
		Functions: 1,
		Blocks:    metrics.Runtime.Blocks,
		Edges:     metrics.Runtime.Edges,
	}

	meta.EvmLisaConfig.ExecutionTimeMs = time.Since(startTime).Milliseconds()

	if meta.Execution.EndTime == "" {
		meta.Execution.EndTime = time.Now().UTC().Format(time.RFC3339)
	}
	meta.Execution.TotalDurationMs = time.Now().Sub(time.Time{}).Milliseconds()
	meta.Execution.Success = true

	return analysis.WriteBenchmarkMetadata(dataDir, chainName, address, meta)
}

// captureEvmFlowMetadata records evmflow analysis results.
func captureEvmFlowMetadata(dataDir, chainName, address string, output *analysis.EvmFlowOutput, startTime time.Time) error {
	meta, err := analysis.LoadBenchmarkMetadata(dataDir, chainName, address)
	if err != nil {
		meta = analysis.NewBenchmarkMetadata(chainName)
		meta.Contract.Address = address
	}

	// Add evmflow data to metadata if we extend BenchmarkMetadata
	// For now, just store execution time
	if meta.Execution.Phases == nil {
		meta.Execution.Phases = make(map[string]analysis.PhaseInfo)
	}

	meta.Execution.Phases["evmflow"] = analysis.PhaseInfo{
		Status:     "success",
		DurationMs: time.Since(startTime).Milliseconds(),
		StartTime:  startTime.UTC().Format(time.RFC3339),
		EndTime:    time.Now().UTC().Format(time.RFC3339),
	}

	return analysis.WriteBenchmarkMetadata(dataDir, chainName, address, meta)
}

// captureComparisonMetadata records CFG comparison metrics.
func captureComparisonMetadata(dataDir, chainName, address string, metrics *analysis.ComparisonMetrics) error {
	meta, err := analysis.LoadBenchmarkMetadata(dataDir, chainName, address)
	if err != nil {
		meta = analysis.NewBenchmarkMetadata(chainName)
		meta.Contract.Address = address
	}

	// Store comparison metrics in execution metadata
	if meta.Execution.Phases == nil {
		meta.Execution.Phases = make(map[string]analysis.PhaseInfo)
	}

	meta.Execution.Phases["compare"] = analysis.PhaseInfo{
		Status:    "success",
		StartTime: time.Now().UTC().Format(time.RFC3339),
		EndTime:   time.Now().UTC().Format(time.RFC3339),
	}

	return analysis.WriteBenchmarkMetadata(dataDir, chainName, address, meta)
}
