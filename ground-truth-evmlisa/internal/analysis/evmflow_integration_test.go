package analysis

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"
)

func TestEvmFlowDOTCountsFromRealOutput(t *testing.T) {
	path := filepath.Join("..", "..", "results", "demo", "01-2tx-contract-drain_sample", "evmflow_output.json")
	data, err := os.ReadFile(path)
	if err != nil {
		t.Skipf("skip: %v", err)
	}

	var out EvmFlowOutput
	if err := json.Unmarshal(data, &out); err != nil {
		t.Fatalf("unmarshal: %v", err)
	}

	consBlocks, consEdges := CountEvmFlowDOTBlocks(out.Graphs.Constructor)
	rtBlocks, rtEdges := CountEvmFlowDOTBlocks(out.Graphs.Runtime)

	t.Logf("Constructor: %d blocks, %d edges", consBlocks, consEdges)
	t.Logf("Runtime: %d blocks, %d edges", rtBlocks, rtEdges)

	totalBlocks := consBlocks + rtBlocks
	totalEdges := consEdges + rtEdges

	// evmflow reports cfg_node_count=21, which is the correct total (excluding START)
	if totalBlocks != int(out.CfgNodeCount) {
		t.Errorf("total DOT blocks (%d) != cfg_node_count (%d)", totalBlocks, out.CfgNodeCount)
	}
	if totalBlocks != int(out.BlockCount) {
		t.Errorf("total DOT blocks (%d) != block_count (%d)", totalBlocks, out.BlockCount)
	}

	// Known counts for this sample:
	// Constructor: 3 blocks (block_0x0000, block_0x0026, block_0x002A), 2 edges
	// Runtime: 18 blocks, 15 edges (original) - start+entry edge removed per section
	if consBlocks != 3 {
		t.Errorf("constructor blocks: expected 3, got %d", consBlocks)
	}
	if consEdges != 2 {
		t.Errorf("constructor edges: expected 2, got %d", consEdges)
	}

	t.Logf("Total: %d blocks, %d edges (matches evmflow cfg_node_count=%d)",
		totalBlocks, totalEdges, out.CfgNodeCount)
}
