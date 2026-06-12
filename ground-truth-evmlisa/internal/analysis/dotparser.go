package analysis

import (
	"fmt"
	"log"
	"strconv"
	"strings"

	"github.com/awalterschulze/gographviz"
)

// StripLegendFromDot removes the cluster_legend subgraph and its legend node from evmlisa DOT output.
func StripLegendFromDot(dotContent []byte) (string, error) {
	graph, err := gographviz.Read(dotContent)
	if err != nil {
		return "", fmt.Errorf("parse dot: %w", err)
	}

	// Remove legend subgraph container
	_ = graph.RemoveSubGraph(graph.Name, "cluster_legend")

	// Remove the legend node from root graph — gographviz stores all nodes at root level
	// regardless of subgraph membership, so RemoveSubGraph alone does not clean the nodes.
	for _, node := range graph.Nodes.Nodes {
		if strings.Contains(strings.ToLower(node.Name), "legend") {
			_ = graph.RemoveNode(graph.Name, node.Name)
		}
	}

	return graph.String(), nil
}

// AnalyzeDotBasic counts nodes (blocks) and edges in cleaned DOT content.
func AnalyzeDotBasic(dotContent string) (blocks, edges int) {
	graph, err := gographviz.Read([]byte(dotContent))
	if err != nil {
		return 0, 0
	}
	blocks = len(graph.Nodes.Nodes)
	edges = len(graph.Edges.Edges)
	return
}

// AnalyzeDotDetailed returns full DOTSectionMetrics from cleaned DOT content.
// Extracts block count and edge list with source/target IDs, types, and PC ranges.
// Skips legend artifact nodes.
func AnalyzeDotDetailed(dotContent string) DOTSectionMetrics {
	graph, err := gographviz.Read([]byte(dotContent))
	if err != nil {
		log.Printf("[dot] analyze error: %v", err)
		return DOTSectionMetrics{}
	}

	m := DOTSectionMetrics{}

	// Build block PC map from node labels, counting only real blocks
	blockPCs := make(map[string]struct{ start, end int }) // node name -> PC range
	for _, node := range graph.Nodes.Nodes {
		if strings.Contains(strings.ToLower(node.Name), "legend") {
			continue
		}
		s, e := extractBlockPCs(node.Attrs["label"])
		blockPCs[node.Name] = struct{ start, end int }{s, e}
	}
	m.Blocks = len(blockPCs)

	// Extract edges, excluding those involving legend nodes
	for _, edge := range graph.Edges.Edges {
		if strings.Contains(strings.ToLower(edge.Src), "legend") ||
			strings.Contains(strings.ToLower(edge.Dst), "legend") {
			continue
		}
		srcPC := blockPCs[edge.Src].end
		dstPC := blockPCs[edge.Dst].start

		m.EdgeList = append(m.EdgeList, DOTEdge{
			Source:   safeNodeID(edge.Src),
			Target:   safeNodeID(edge.Dst),
			EdgeType: parseEdgeColor(edge.Attrs["color"]),
			SourcePC: srcPC,
			TargetPC: dstPC,
		})
	}
	m.Edges = len(m.EdgeList)

	return m
}

// extractBlockPCs parses evmlisa node label to get first/last instruction PC.
// Label format: "Entry point 0\n---\nPC: OPCODE\l..." or "PC: OPCODE\l..."
func extractBlockPCs(label string) (startPC, endPC int) {
	label = strings.TrimSpace(label)
	label = strings.Trim(label, `"`)
	label = strings.ReplaceAll(label, `\l`, "\n")
	label = strings.ReplaceAll(label, `\n`, "\n")

	lines := strings.Split(label, "\n")
	var pcs []int
	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" || strings.HasPrefix(line, "Entry point") || strings.HasPrefix(line, "-") {
			continue
		}
		if pc, _, ok := parsePCOpcode(line); ok {
			pcs = append(pcs, pc)
		}
	}
	if len(pcs) > 0 {
		return pcs[0], pcs[len(pcs)-1]
	}
	return 0, 0
}

// parsePCOpcode extracts PC and opcode from "PC: OPCODE [operand]"
func parsePCOpcode(line string) (pc int, opcode string, ok bool) {
	colon := strings.Index(line, ":")
	if colon < 0 {
		return 0, "", false
	}
	pc, err := strconv.Atoi(strings.TrimSpace(line[:colon]))
	if err != nil {
		return 0, "", false
	}
	opcode = strings.TrimSpace(line[colon+1:])
	if opcode == "" {
		return 0, "", false
	}
	return pc, opcode, true
}

// parseEdgeColor maps DOT edge color attribute to edge type string.
func parseEdgeColor(color string) string {
	color = strings.TrimSpace(color)
	color = strings.Trim(color, `"`)
	switch color {
	case "#000000", "black":
		return "unconditional"
	case "#B70000", "red":
		return "false_branch"
	case "#5F9747", "green":
		return "true_branch"
	default:
		return "unconditional"
	}
}

// safeNodeID converts DOT node name to int ID.
func safeNodeID(name string) int {
	name = strings.Trim(name, `"`)
	n, err := strconv.Atoi(name)
	if err != nil {
		return 0
	}
	return n
}

// isStartNode checks if a DOT node name is the synthetic START node.
func isStartNode(name string) bool {
	name = strings.Trim(name, `"`)
	return strings.EqualFold(name, "start")
}

// CountEvmFlowDOTBlocks returns block/edge counts from evmflow DOT, excluding START artifacts.
func CountEvmFlowDOTBlocks(dotContent string) (blocks, edges int) {
	if dotContent == "" {
		return 0, 0
	}
	graph, err := gographviz.Read([]byte(dotContent))
	if err != nil {
		log.Printf("[dot] evmflow parse error: %v", err)
		return 0, 0
	}

	// Count blocks: all nodes except START
	for _, node := range graph.Nodes.Nodes {
		if !isStartNode(node.Name) {
			blocks++
		}
	}

	// Count edges: exclude edges from/to START
	for _, edge := range graph.Edges.Edges {
		if !isStartNode(edge.Src) && !isStartNode(edge.Dst) {
			edges++
		}
	}

	return blocks, edges
}
