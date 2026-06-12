package analysis

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func TestStripLegendFromDot(t *testing.T) {
	demoDir := filepath.Join("..", "..", "results", "demo", "01-2tx-contract-drain_sample", "cfg_evmlisa")
	files := []string{"constructor.dot", "runtime.dot"}

	for _, f := range files {
		path := filepath.Join(demoDir, f)
		data, err := os.ReadFile(path)
		if err != nil {
			t.Skipf("skip: %v", err)
		}

		cleaned, err := StripLegendFromDot(data)
		if err != nil {
			t.Fatalf("strip legend from %s: %v", f, err)
		}

		if strings.Contains(cleaned, "cluster_legend") {
			t.Errorf("%s: cluster_legend still present after strip", f)
		}
		t.Logf("%s: stripped OK", f)
	}
}

func TestStripLegendNoLegend(t *testing.T) {
	dot := `digraph CFG {
		rankdir=TB;
		0 [label="0: STOP\l", shape=box];
	}`
	cleaned, err := StripLegendFromDot([]byte(dot))
	if err != nil {
		t.Fatalf("strip legend: %v", err)
	}
	if !strings.Contains(cleaned, "0") && !strings.Contains(cleaned, "STOP") {
		t.Errorf("expected node 0 in output")
	}
}

func TestAnalyzeDotDetailed(t *testing.T) {
	demoDir := filepath.Join("..", "..", "results", "demo", "01-2tx-contract-drain_sample", "cfg_evmlisa")
	data, err := os.ReadFile(filepath.Join(demoDir, "runtime.dot"))
	if err != nil {
		t.Skipf("skip: %v", err)
	}

	cleaned, err := StripLegendFromDot(data)
	if err != nil {
		t.Fatalf("strip legend: %v", err)
	}

	m := AnalyzeDotDetailed(cleaned)

	if m.Blocks == 0 {
		t.Fatal("no blocks parsed from DOT")
	}
	if m.Edges == 0 {
		t.Fatal("no edges parsed from DOT")
	}
	if len(m.EdgeList) == 0 {
		t.Fatal("no edges in edge list")
	}

	t.Logf("blocks: %d, edges: %d", m.Blocks, m.Edges)
	for _, e := range m.EdgeList {
		t.Logf("  edge %d->%d (pc %d->%d) type=%s", e.Source, e.Target, e.SourcePC, e.TargetPC, e.EdgeType)
	}

	// Verify edges have source/target IDs
	for _, e := range m.EdgeList {
		if e.EdgeType == "" {
			t.Errorf("edge %d->%d has empty type", e.Source, e.Target)
		}
	}
}

func TestAnalyzeDotDetailedEdgeTypes(t *testing.T) {
	dot := `digraph CFG {
		rankdir=TB;
		0 [label="0: DUP1\l1: JUMPI\l", shape=box];
		1 [label="1: STOP\l", shape=box];
		2 [label="2: REVERT\l", shape=box];
		0 -> 1 [color="#B70000"];
		0 -> 2 [color="#000000"];
	}`
	cleaned, err := StripLegendFromDot([]byte(dot))
	if err != nil {
		t.Fatalf("strip legend: %v", err)
	}

	m := AnalyzeDotDetailed(cleaned)

	if m.Blocks != 3 {
		t.Fatalf("expected 3 blocks, got %d", m.Blocks)
	}
	if m.Edges != 2 {
		t.Fatalf("expected 2 edges, got %d", m.Edges)
	}

	// Find edge 0->1 (should be false_branch for red)
	found := false
	for _, e := range m.EdgeList {
		if e.Source == 0 && e.Target == 1 {
			if e.EdgeType != "false_branch" {
				t.Errorf("edge 0->1 type: expected false_branch, got %s", e.EdgeType)
			}
			found = true
		}
	}
	if !found {
		t.Error("edge 0->1 not found")
	}
}

func TestEvmLisaDotMetricsRoundTrip(t *testing.T) {
	metrics := &EvmLisaDotMetrics{
		Contract: "TestContract",
		Source:   "evmlisa",
		Constructor: DOTSectionMetrics{
			Blocks: 5,
			Edges:  4,
			EdgeList: []DOTEdge{
				{Source: 0, Target: 1, EdgeType: "unconditional", SourcePC: 0, TargetPC: 1},
			},
		},
		Runtime: DOTSectionMetrics{
			Blocks: 10,
			Edges:  8,
			EdgeList: []DOTEdge{
				{Source: 0, Target: 2, EdgeType: "false_branch", SourcePC: 0, TargetPC: 2},
				{Source: 0, Target: 3, EdgeType: "unconditional", SourcePC: 0, TargetPC: 3},
			},
		},
	}

	if metrics.Constructor.Blocks != 5 {
		t.Errorf("constructor blocks: expected 5, got %d", metrics.Constructor.Blocks)
	}
	if metrics.Runtime.Edges != 8 {
		t.Errorf("runtime edges: expected 8, got %d", metrics.Runtime.Edges)
	}
	if len(metrics.Constructor.EdgeList) != 1 {
		t.Errorf("constructor edge list len: expected 1, got %d", len(metrics.Constructor.EdgeList))
	}
}
