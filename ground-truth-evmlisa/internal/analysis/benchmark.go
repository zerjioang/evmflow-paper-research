package analysis

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"time"
)

// BenchmarkMetadata captures all inputs, outputs, and configuration for reproducible evaluation.
type BenchmarkMetadata struct {
	ToolVersion   string                 `json:"tool_version"`
	Timestamp     string                 `json:"timestamp"`
	Chain         string                 `json:"chain"`
	Contract      ContractMetadata       `json:"contract"`
	Compilation   CompilationMetadata    `json:"compilation"`
	EvmLisaConfig EvmLisaMetadata        `json:"evmlisa"`
	Execution     ExecutionMetadata      `json:"execution"`
}

type ContractMetadata struct {
	Address     string `json:"address"`
	Name        string `json:"name"`
	SourceFile  string `json:"source_file"`
	SourceHash  string `json:"source_hash,omitempty"`
	SourceLines int    `json:"source_lines,omitempty"`
}

type CompilationMetadata struct {
	Input  CompilationInput  `json:"input"`
	Output CompilationOutput `json:"output"`
}

type CompilationInput struct {
	CompilerVersion string         `json:"compiler_version"`
	CompilerSource  string         `json:"compiler_source"` // "solc-select", "native", etc
	OptimizationUsed bool          `json:"optimization_used"`
	OptimizationRuns int           `json:"optimization_runs"`
	EVMVersion       string        `json:"evm_version"`
	SourceFiles     []string       `json:"source_files"`
	Settings        map[string]interface{} `json:"settings,omitempty"`
}

type CompilationOutput struct {
	CreationBytecodeLength int    `json:"creation_bytecode_length"`
	RuntimeBytecodeLength  int    `json:"runtime_bytecode_length"`
	ArtifactSize           int    `json:"artifact_size_bytes"`
	CompilationDurationMs  int64  `json:"compilation_duration_ms"`
	Success                bool   `json:"success"`
}

type EvmLisaMetadata struct {
	Config          EvmLisaConfig      `json:"config"`
	ConstructorCFG  CFGMetrics         `json:"constructor_cfg"`
	RuntimeCFG      CFGMetrics         `json:"runtime_cfg"`
	ExecutionTimeMs int64              `json:"execution_time_ms"`
	DockerImage     string             `json:"docker_image"`
	ImageDigest     string             `json:"image_digest,omitempty"`
}

type EvmLisaConfig struct {
	Flags []string `json:"flags"`
}

type CFGMetrics struct {
	Functions      int `json:"functions"`
	Blocks         int `json:"blocks"`
	Edges          int `json:"edges"`
	Instructions   int `json:"total_instructions"`
	MaxBlockSize   int `json:"max_block_instructions"`
	MinBlockSize   int `json:"min_block_instructions"`
	AvgBlockSize   float64 `json:"avg_block_instructions"`
}

type ExecutionMetadata struct {
	StartTime       string                 `json:"start_time"`
	EndTime         string                 `json:"end_time"`
	TotalDurationMs int64                  `json:"total_duration_ms"`
	Phases          map[string]PhaseInfo   `json:"phases"`
	Success         bool                   `json:"success"`
	Errors          []string               `json:"errors,omitempty"`
}

type PhaseInfo struct {
	Status        string `json:"status"` // "success", "failed", "skipped"
	DurationMs    int64  `json:"duration_ms"`
	StartTime     string `json:"start_time"`
	EndTime       string `json:"end_time"`
	ErrorMessage  string `json:"error,omitempty"`
}

// WriteBenchmarkMetadata writes comprehensive metadata to JSON file.
func WriteBenchmarkMetadata(dataDir, chain, address string, meta *BenchmarkMetadata) error {
	contractDir := filepath.Join(dataDir, chain, address)
	outputPath := filepath.Join(contractDir, "benchmark_metadata.json")

	data, err := json.MarshalIndent(meta, "", "  ")
	if err != nil {
		return fmt.Errorf("marshal metadata: %w", err)
	}

	return os.WriteFile(outputPath, data, 0644)
}

// LoadBenchmarkMetadata reads metadata from JSON file.
func LoadBenchmarkMetadata(dataDir, chain, address string) (*BenchmarkMetadata, error) {
	contractDir := filepath.Join(dataDir, chain, address)
	inputPath := filepath.Join(contractDir, "benchmark_metadata.json")

	data, err := os.ReadFile(inputPath)
	if err != nil {
		return nil, fmt.Errorf("read benchmark_metadata.json: %w", err)
	}

	var meta BenchmarkMetadata
	if err := json.Unmarshal(data, &meta); err != nil {
		return nil, fmt.Errorf("unmarshal metadata: %w", err)
	}

	return &meta, nil
}

// NewBenchmarkMetadata creates a new benchmark metadata with current timestamp.
func NewBenchmarkMetadata(chain string) *BenchmarkMetadata {
	return &BenchmarkMetadata{
		ToolVersion: "1.0.0",
		Timestamp:   time.Now().UTC().Format(time.RFC3339),
		Chain:       chain,
		Execution: ExecutionMetadata{
			StartTime: time.Now().UTC().Format(time.RFC3339),
			Phases:    make(map[string]PhaseInfo),
		},
	}
}
