package analysis

import (
	"encoding/json"
	"fmt"
	"log"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"strings"
)

type EvmFlowOutput struct {
	Name                string      `json:"name"`
	ExecTimeMs          int         `json:"exec_time_ms"`
	ExecTimeMicros      int         `json:"exec_time_micros"`
	Errored             bool        `json:"errored"`
	Error               string      `json:"error"`
	Timeout             bool        `json:"timeout"`
	MetadataDetected    bool        `json:"metadata_detected"`
	MetadataSection     string      `json:"metadata_section"`
	MetadataHash        string      `json:"metadata_hash"`
	MetadataSectionSize int         `json:"metadata_section_size"`
	SolidityVersion     string      `json:"solidity_version"`
	CfgNodeCount        int         `json:"cfg_node_count"`
	Bytecode            string      `json:"bytecode"`
	IsOnlyRuntime       bool        `json:"is_only_runtime"`
	Vulnerabilities     []any       `json:"vulnerabilities"`
	Graphs              EvmFlowGraphs `json:"graphs"`
	SectionData         SectionData `json:"section_data"`
	Coverage            float64     `json:"coverage"`
	InvalidBytecode     bool        `json:"invalid_bytecode"`
	InvalidPercentage   float64     `json:"invalid_percentage"`
	BlockCount          uint64      `json:"block_count"`
}

type EvmFlowGraphs struct {
	Runtime     string `json:".runtime"`
	Constructor string `json:".constructor"`
}

type SectionStats struct {
	RenderedBlocks           int     `json:"rendered_blocks"`
	ExecutedBlocks           int     `json:"executed_blocks"`
	TotalBlocks              int     `json:"total_blocks"`
	Coverage                 float64 `json:"coverage"`
	HiddenBlocks             int     `json:"hidden_blocks"`
	OpcodeRenderInstruction  int     `json:"opcode_render_instruction"`
	YulRenderInstruction     int     `json:"yul_render_instruction"`
	YulImprovementPercentage float64 `json:"yul_improvement_percentage"`
}

type SectionData struct {
	Runtime     SectionStats `json:".runtime"`
	Constructor SectionStats `json:".constructor"`
}

// ExtractEvmFlowCFG runs evmflow on full creation bytecode and extracts CFG.
func ExtractEvmFlowCFG(dataDir, chain, address, contractName string) (*EvmFlowOutput, error) {
	contractDir := filepath.Join(dataDir, chain, strings.ToLower(address))
	cfgDir := filepath.Join(contractDir, "cfg_evmflow")

	if err := os.MkdirAll(cfgDir, 0755); err != nil {
		return nil, err
	}

	creationBytecode, _, err := extractBytecodes(dataDir, chain, address, contractName)
	if err != nil {
		return nil, err
	}

	// Run evmflow on full creation bytecode (includes constructor and runtime code)
	output, err := runEvmFlow(creationBytecode)
	if err != nil {
		return nil, fmt.Errorf("evmflow execution failed: %w", err)
	}

	// Save DOT graphs
	if output.Graphs.Constructor != "" {
		dotPath := filepath.Join(cfgDir, "constructor.dot")
		if err := os.WriteFile(dotPath, []byte(output.Graphs.Constructor), 0644); err != nil {
			log.Printf("warn: failed to write constructor.dot: %v", err)
		}
	}

	if output.Graphs.Runtime != "" {
		dotPath := filepath.Join(cfgDir, "runtime.dot")
		if err := os.WriteFile(dotPath, []byte(output.Graphs.Runtime), 0644); err != nil {
			log.Printf("warn: failed to write runtime.dot: %v", err)
		}
	}

	return output, nil
}

// runEvmFlow executes evmflow container on given bytecode.
func runEvmFlow(bytecode string) (*EvmFlowOutput, error) {
	// Validate bytecode format: hex string with optional 0x prefix
	hexRegex := regexp.MustCompile(`^(0x)?[0-9a-fA-F]+$`)
	if !hexRegex.MatchString(bytecode) {
		return nil, fmt.Errorf("invalid bytecode format: must be hex string")
	}

	tmpDir, err := os.MkdirTemp("", "evmflow-*")
	if err != nil {
		return nil, fmt.Errorf("create temp dir: %w", err)
	}
	defer os.RemoveAll(tmpDir)

	// Pass bytecode as separate argument instead of interpolating into shell string
	cmd := exec.Command("docker", "run", "--rm",
		"-v", fmt.Sprintf("%s:/out", tmpDir),
		"--entrypoint", "./measure.sh",
		"local/paper:latest",
		"/app/detector-linux.elf", "analyze", bytecode)

	out, err := cmd.CombinedOutput()
	if err != nil {
		return nil, fmt.Errorf("evmflow execution failed: %w", err)
	}

	// Extract JSON between markers
	output := string(out)
	startIdx := strings.Index(output, "paper_output_begin")
	endIdx := strings.Index(output, "paper_output_end")

	if startIdx == -1 || endIdx == -1 || endIdx <= startIdx {
		return nil, fmt.Errorf("paper output markers not found in output")
	}

	startPos := startIdx + len("paper_output_begin")
	jsonStr := output[startPos:endIdx]

	var result EvmFlowOutput
	if err := json.Unmarshal([]byte(jsonStr), &result); err != nil {
		return nil, fmt.Errorf("unmarshal evmflow output: %w", err)
	}

	return &result, nil
}

// ComparisonMetrics holds edge comparison results between two CFG tools.
type ComparisonMetrics struct {
	Tool1Name          string      `json:"tool1_name"` // "evmlisa"
	Tool2Name          string      `json:"tool2_name"` // "evmflow"
	ConstructorMetrics EdgeMetrics `json:"constructor"`
	RuntimeMetrics     EdgeMetrics `json:"runtime"`
	AggregatedMetrics  EdgeMetrics `json:"aggregated"`
}

type EdgeMetrics struct {
	Tool1Edges      int     `json:"tool1_edges"`
	Tool2Edges      int     `json:"tool2_edges"`
	Tool1Blocks     int     `json:"tool1_blocks"`      // evmlisa block count
	Tool2Blocks     int     `json:"tool2_blocks"`      // evmflow block count
	Tool1DeadBlocks int     `json:"tool1_dead_blocks"` // blocks ending in JUMP/JUMPI with no outgoing edges
	MatchedEdges    int     `json:"matched_edges"`
	SpuriousEdges   int     `json:"spurious_edges"` // in tool2 but not tool1
	MissingEdges    int     `json:"missing_edges"`  // in tool1 but not tool2
	Precision       float64 `json:"precision"`      // matched / tool2_edges
	Recall          float64 `json:"recall"`         // matched / tool1_edges
	F1              float64 `json:"f1_score"`
	Jaccard         float64 `json:"jaccard"`
}

// CompareCFGTools compares evmlisa (from DOT) and evmflow CFG metrics.
// Counts evmflow blocks/edges from DOT graphs directly, excluding START artifacts.
func CompareCFGTools(evmlisaMetrics *EvmLisaDotMetrics, evmflowOut *EvmFlowOutput) *ComparisonMetrics {
	metrics := &ComparisonMetrics{
		Tool1Name: "evmlisa",
		Tool2Name: "evmflow",
	}

	// Parse evmflow DOT graphs to count actual blocks (excluding START)
	constructorBlocks, constructorEdges := CountEvmFlowDOTBlocks(evmflowOut.Graphs.Constructor)
	runtimeBlocks, runtimeEdges := CountEvmFlowDOTBlocks(evmflowOut.Graphs.Runtime)

	// Compare constructor
	if evmflowOut.Graphs.Constructor != "" {
		metrics.ConstructorMetrics = compareEdgeCounts(
			evmlisaMetrics.Constructor.Edges,
			evmlisaMetrics.Constructor.Blocks,
			evmlisaMetrics.Constructor.DeadBlocks,
			constructorEdges,
			constructorBlocks,
		)
	}

	// Compare runtime
	if evmflowOut.Graphs.Runtime != "" {
		metrics.RuntimeMetrics = compareEdgeCounts(
			evmlisaMetrics.Runtime.Edges,
			evmlisaMetrics.Runtime.Blocks,
			evmlisaMetrics.Runtime.DeadBlocks,
			runtimeEdges,
			runtimeBlocks,
		)
	}

	// Aggregate
	totalEvmlisaEdges := evmlisaMetrics.Constructor.Edges + evmlisaMetrics.Runtime.Edges
	totalEvmlisaBlocks := evmlisaMetrics.Constructor.Blocks + evmlisaMetrics.Runtime.Blocks
	totalEvmlisaDead := evmlisaMetrics.Constructor.DeadBlocks + evmlisaMetrics.Runtime.DeadBlocks
	totalEvmflowEdges := constructorEdges + runtimeEdges
	totalEvmflowBlocks := constructorBlocks + runtimeBlocks

	if totalEvmflowEdges > 0 || totalEvmflowBlocks > 0 {
		metrics.AggregatedMetrics = EdgeMetrics{
			Tool1Edges:      totalEvmlisaEdges,
			Tool2Edges:      totalEvmflowEdges,
			Tool1Blocks:     totalEvmlisaBlocks,
			Tool2Blocks:     totalEvmflowBlocks,
			Tool1DeadBlocks: totalEvmlisaDead,
			MatchedEdges:    min(totalEvmlisaEdges, totalEvmflowEdges),
			SpuriousEdges:   max(0, totalEvmflowEdges-totalEvmlisaEdges),
			MissingEdges:    max(0, totalEvmlisaEdges-totalEvmflowEdges),
		}
		computeMetrics(&metrics.AggregatedMetrics)
	} else {
		metrics.AggregatedMetrics = EdgeMetrics{
			Tool1Edges:      metrics.ConstructorMetrics.Tool1Edges + metrics.RuntimeMetrics.Tool1Edges,
			Tool2Edges:      metrics.ConstructorMetrics.Tool2Edges + metrics.RuntimeMetrics.Tool2Edges,
			Tool1Blocks:     metrics.ConstructorMetrics.Tool1Blocks + metrics.RuntimeMetrics.Tool1Blocks,
			Tool2Blocks:     metrics.ConstructorMetrics.Tool2Blocks + metrics.RuntimeMetrics.Tool2Blocks,
			Tool1DeadBlocks: metrics.ConstructorMetrics.Tool1DeadBlocks + metrics.RuntimeMetrics.Tool1DeadBlocks,
			MatchedEdges:    metrics.ConstructorMetrics.MatchedEdges + metrics.RuntimeMetrics.MatchedEdges,
			SpuriousEdges:   metrics.ConstructorMetrics.SpuriousEdges + metrics.RuntimeMetrics.SpuriousEdges,
			MissingEdges:    metrics.ConstructorMetrics.MissingEdges + metrics.RuntimeMetrics.MissingEdges,
		}
		computeMetrics(&metrics.AggregatedMetrics)
	}

	return metrics
}

// compareEdgeCounts compares edge counts between tools using counts as proxy for edge matching.
func compareEdgeCounts(evmlisaEdges, evmlisaBlocks, evmlisaDeadBlocks, evmflowEdges, evmflowBlocks int) EdgeMetrics {
	metrics := EdgeMetrics{
		Tool1Edges:      evmlisaEdges,
		Tool1Blocks:     evmlisaBlocks,
		Tool1DeadBlocks: evmlisaDeadBlocks,
		Tool2Edges:      evmflowEdges,
		Tool2Blocks:     evmflowBlocks,
	}

	if metrics.Tool2Edges > 0 {
		metrics.MatchedEdges = min(metrics.Tool1Edges, metrics.Tool2Edges)
		metrics.SpuriousEdges = max(0, metrics.Tool2Edges-metrics.Tool1Edges)
		metrics.MissingEdges = max(0, metrics.Tool1Edges-metrics.Tool2Edges)
	}

	computeMetrics(&metrics)
	return metrics
}

// computeMetrics calculates derived metrics.
func computeMetrics(m *EdgeMetrics) {
	if m.Tool2Edges > 0 {
		m.Precision = float64(m.MatchedEdges) / float64(m.Tool2Edges)
	}
	if m.Tool1Edges > 0 {
		m.Recall = float64(m.MatchedEdges) / float64(m.Tool1Edges)
	}

	if m.Precision+m.Recall > 0 {
		m.F1 = 2 * (m.Precision * m.Recall) / (m.Precision + m.Recall)
	}

	total := m.Tool1Edges + m.Tool2Edges - m.MatchedEdges
	if total > 0 {
		m.Jaccard = float64(m.MatchedEdges) / float64(total)
	}
}

func min(a, b int) int {
	if a < b {
		return a
	}
	return b
}

func max(a, b int) int {
	if a > b {
		return a
	}
	return b
}
