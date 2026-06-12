package analysis

import (
	"testing"
)

func TestCountEvmFlowDOTBlocks(t *testing.T) {
	dot := `digraph CFG {
	start [label="START", shape="invhouse"];
	start -> block_0x0000 [label="entrypoint"];
	block_0x0000 [label="..."];
	block_0x004C [label="..."];
	block_0x0051 [label="..."];
	block_0x0000 -> block_0x004C [label="false", color="red"];
	block_0x0000 -> block_0x0051 [label="true", color="green"];
}`

	blocks, edges := CountEvmFlowDOTBlocks(dot)

	if blocks != 3 {
		t.Errorf("expected 3 blocks (start excluded), got %d", blocks)
	}
	if edges != 2 {
		t.Errorf("expected 2 edges (start entry edge excluded), got %d", edges)
	}
}

func TestCountEvmFlowDOTBlocksEmpty(t *testing.T) {
	blocks, edges := CountEvmFlowDOTBlocks("")
	if blocks != 0 || edges != 0 {
		t.Errorf("expected 0,0 for empty DOT, got %d,%d", blocks, edges)
	}
}

func TestCountEvmFlowDOTBlocksOnlyStart(t *testing.T) {
	dot := `digraph CFG {
	start [label="START", shape="invhouse"];
}`
	blocks, edges := CountEvmFlowDOTBlocks(dot)
	if blocks != 0 {
		t.Errorf("expected 0 blocks, got %d", blocks)
	}
	if edges != 0 {
		t.Errorf("expected 0 edges, got %d", edges)
	}
}

func TestIsStartNode(t *testing.T) {
	cases := []struct {
		name     string
		expected bool
	}{
		{"start", true},
		{`"start"`, true},
		{"START", true},
		{"block_0x0000", false},
		{"0", false},
		{"", false},
	}
	for _, c := range cases {
		if isStartNode(c.name) != c.expected {
			t.Errorf("isStartNode(%q) = %v, want %v", c.name, !c.expected, c.expected)
		}
	}
}

func TestCountEvmFlowDOTBlocksRealSample(t *testing.T) {
	// From actual evmflow output: 3 real blocks in constructor
	dot := `digraph CFG {
	start [label="START", shape="invhouse"];
	start -> block_0x0000 [label="entrypoint"];
	block_0x0000 [label="..."];
	block_0x0026 [label="..."];
	block_0x002A [label="..."];
	block_0x0000 -> block_0x002A [label="true", color="green"];
	block_0x0000 -> block_0x0026 [label="false", color="red"];
}`

	blocks, edges := CountEvmFlowDOTBlocks(dot)

	if blocks != 3 {
		t.Errorf("expected 3 blocks, got %d", blocks)
	}
	if edges != 2 {
		t.Errorf("expected 2 edges, got %d", edges)
	}
}
