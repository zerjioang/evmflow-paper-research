package analysis

// Block is a basic block in a CFG.
type Block struct {
	ID         int      `json:"id"`
	StartPC    int      `json:"start_pc"`
	EndPC      int      `json:"end_pc"`
	Label      string   `json:"label,omitempty"`
	BlockType  string   `json:"block_type"` // entry, exit, regular, if, loop
	Terminator string   `json:"terminator"` // JUMP, JUMPI, STOP, RETURN, REVERT, INVALID, SELFDESTRUCT, FALLTHROUGH
	Opcodes    []string `json:"opcodes"`
}

// Edge is a directed edge between two basic blocks.
type Edge struct {
	FromBlock int    `json:"from_block"`
	ToBlock   int    `json:"to_block"`
	FromPC    int    `json:"from_pc"`
	ToPC      int    `json:"to_pc"`
	EdgeType  string `json:"edge_type"` // unconditional, true_branch, false_branch, fallthrough
	Resolved  bool   `json:"resolved"`
}

// CFG is the full CFG for a contract.
type CFG struct {
	Contract string  `json:"contract"`
	Source   string  `json:"source"` // "evmlisa" or "bytecode"
	Blocks   []Block `json:"blocks"`
	Edges    []Edge  `json:"edges"`
}

// DOTEdge captures an edge from DOT graph with source, target block IDs and edge type.
type DOTEdge struct {
	Source   int    `json:"source"`
	Target   int    `json:"target"`
	EdgeType string `json:"edge_type"` // unconditional, false_branch, true_branch
	SourcePC int    `json:"source_pc"`
	TargetPC int    `json:"target_pc"`
}

// DOTSectionMetrics holds block/edge data for one DOT graph section.
type DOTSectionMetrics struct {
	Blocks     int       `json:"blocks"`
	Edges      int       `json:"edges"`
	DeadBlocks int       `json:"dead_blocks"` // blocks ending in JUMP/JUMPI with no outgoing edges
	EdgeList   []DOTEdge `json:"edge_list"`
}

// EvmLisaDotMetrics holds detailed block/edge data extracted from evmlisa DOT graphs.
type EvmLisaDotMetrics struct {
	Contract    string            `json:"contract"`
	Source      string            `json:"source"`
	Sound       bool              `json:"sound"`
	Constructor DOTSectionMetrics `json:"constructor"`
	Runtime     DOTSectionMetrics `json:"runtime"`
}

type FuncMetrics struct {
	Name             string  `json:"name"`
	SourceEdges      int     `json:"source_edges"`
	BytecodeEdges    int     `json:"bytecode_edges"`
	Matched          int     `json:"matched"`
	Missing          int     `json:"missing"`
	Spurious         int     `json:"spurious"`
	Precision        float64 `json:"precision"`
	Recall           float64 `json:"recall"`
	F1Score          float64 `json:"f1_score"`
	Jaccard          float64 `json:"jaccard"`
	EdgeExcessRatio  float64 `json:"edge_excess_ratio"`
	EdgeDeficitRatio float64 `json:"edge_deficit_ratio"`
}

// ComparisonResult is the output of comparing a source CFG against a bytecode CFG.
type ComparisonResult struct {
	Contract         string        `json:"contract"`
	Chain            string        `json:"chain"`
	Address          string        `json:"address"`
	SourceEdges      int           `json:"source_edges"`
	BytecodeEdges    int           `json:"bytecode_edges"`
	Matched          int           `json:"matched"`
	Missing          int           `json:"missing"`
	Spurious         int           `json:"spurious"`
	Precision        float64       `json:"precision"`
	Recall           float64       `json:"recall"`
	F1Score          float64       `json:"f1_score"`
	Jaccard          float64       `json:"jaccard"`
	EdgeExcessRatio  float64       `json:"edge_excess_ratio"`
	EdgeDeficitRatio float64       `json:"edge_deficit_ratio"`
	UnresolvedJumps  int           `json:"unresolved_jumps"`
	PerFunction      []FuncMetrics `json:"per_function"`
}

// ContractMetrics is the final rolled-up metrics for a contract.
type ContractMetrics struct {
	Contract           string  `json:"contract"`
	Chain              string  `json:"chain"`
	Address            string  `json:"address"`
	TotalFunctions     int     `json:"total_functions"`
	TotalSourceEdges   int     `json:"total_source_edges"`
	TotalBytecodeEdges int     `json:"total_bytecode_edges"`
	Matched            int     `json:"matched"`
	Missing            int     `json:"missing"`
	Spurious           int     `json:"spurious"`
	Precision          float64 `json:"precision"`
	Recall             float64 `json:"recall"`
	F1Score            float64 `json:"f1_score"`
	Jaccard            float64 `json:"jaccard"`
	EdgeExcessRatio    float64 `json:"edge_excess_ratio"`
	EdgeDeficitRatio   float64 `json:"edge_deficit_ratio"`
	UnresolvedJumps    int     `json:"unresolved_jumps"`
}

// safeDiv divides numerator by denominator, returning 0.0 if denominator is zero.
func safeDiv(num, den float64) float64 {
	if den == 0 {
		return 0.0
	}
	return num / den
}

// ComputeMetrics fills in Precision/Recall/F1/Jaccard/EdgeExcessRatio/EdgeDeficitRatio.
func ComputeMetrics(tp, fp, fn, sourceEdges, bytecodeEdges int) (precision, recall, f1, jaccard, eer, edr float64) {
	precision = safeDiv(float64(tp), float64(tp+fp))
	recall = safeDiv(float64(tp), float64(tp+fn))
	f1 = safeDiv(2*precision*recall, precision+recall)
	jaccard = safeDiv(float64(tp), float64(tp+fp+fn))
	eer = safeDiv(float64(bytecodeEdges-sourceEdges), float64(sourceEdges))
	edr = safeDiv(float64(fn), float64(sourceEdges))
	return
}
