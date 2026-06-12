package analysis

import (
	"encoding/json"
	"fmt"
	"log"
	"os"
	"os/exec"
	"path/filepath"
	"strings"

	"github.com/evmflow-security/etherscan-go/internal/compiler"
)

type evmLisaOutput struct {
	BasicBlocks     []evmLisaBlock `json:"basic_blocks"`
	Vulnerabilities evmLisaVulns   `json:"vulnerabilities"`
}

type evmLisaBlock struct {
	ID            int            `json:"id"`
	Instructions  []evmLisaInstr `json:"instructions"`
	OutgoingEdges []evmLisaEdge  `json:"outgoing_edges"`
	LastInstr     string         `json:"last_instruction"`
}

type evmLisaInstr struct {
	PC          int    `json:"pc"`
	Instruction string `json:"instruction"`
}

type evmLisaEdge struct {
	Target *int `json:"target,omitempty"`
}

type evmLisaVulns struct {
	TxOrigin             int `json:"tx_origin"`
	Reentrancy           int `json:"reentrancy"`
	RandomnessDependency int `json:"randomness_dependency"`
}

// EnsureEvmLisaImage checks if the evmlisa Docker image is available.
func EnsureEvmLisaImage() bool {
	cmd := exec.Command("docker", "images", "-q", "local/evm-lisa:latest")
	out, err := cmd.Output()
	if err == nil && len(out) > 0 {
		return true
	}

	log.Printf("[evmlisa] WARNING: local/evm-lisa:latest image not found")
	log.Printf("[evmlisa] Ensure Docker image is built: docker build -t local/evm-lisa:latest .")
	return false
}

// extractBytecodes reads both creation and deployed bytecode from compiled artifacts.
func extractBytecodes(dataDir, chain, address, contractName string) (creation, deployed string, err error) {
	contractDir := filepath.Join(dataDir, chain, strings.ToLower(address))
	artifactsPath := filepath.Join(contractDir, "compilation", "artifacts.json")

	data, err := os.ReadFile(artifactsPath)
	if err != nil {
		return "", "", fmt.Errorf("read artifacts.json: %w", err)
	}

	var artifacts compiler.ArtifactsOutput
	if err := json.Unmarshal(data, &artifacts); err != nil {
		return "", "", fmt.Errorf("unmarshal artifacts.json: %w", err)
	}

	// Try to find exact contract name first
	for _, contracts := range artifacts.Contracts {
		if c, ok := contracts[contractName]; ok {
			if c.EVM.Bytecode.Object != "" && c.EVM.DeployedBytecode.Object != "" {
				return c.EVM.Bytecode.Object, c.EVM.DeployedBytecode.Object, nil
			}
		}
	}

	// Case-insensitive fallback: contract name in DB may differ in case from artifacts
	lowerName := strings.ToLower(contractName)
	for _, contracts := range artifacts.Contracts {
		for name, c := range contracts {
			if strings.ToLower(name) == lowerName {
				if c.EVM.Bytecode.Object != "" && c.EVM.DeployedBytecode.Object != "" {
					return c.EVM.Bytecode.Object, c.EVM.DeployedBytecode.Object, nil
				}
			}
		}
	}

	// Last resort: return the contract with the largest bytecode.
	// The main contract in a file is typically the largest; smaller ones
	// are libraries, interfaces, or abstract parents.
	var bestCreation, bestDeployed string
	for _, contracts := range artifacts.Contracts {
		for _, c := range contracts {
			if len(c.EVM.Bytecode.Object) > len(bestCreation) {
				bestCreation = c.EVM.Bytecode.Object
				bestDeployed = c.EVM.DeployedBytecode.Object
			}
		}
	}
	if bestCreation != "" && bestDeployed != "" {
		return bestCreation, bestDeployed, nil
	}

	return "", "", fmt.Errorf("no bytecode found for contract %s", contractName)
}

// runEvmLisaWithDot executes evmlisa and returns both the parsed output and DOT graph.
// When sound is true, adds --link-unsound-jumps-to-all-jumpdest for over-approximate CFG.
func runEvmLisaWithDot(bytecode string, sound bool) (*evmLisaOutput, string, error) {
	tmpDir, err := os.MkdirTemp("", "evmlisa-*")
	if err != nil {
		return nil, "", fmt.Errorf("create temp dir: %w", err)
	}
	defer os.RemoveAll(tmpDir)

	args := []string{"--bytecode", bytecode,
		"--show-all-instructions-in-cfg",
		"--paper-stats",
		"--output-directory-path", "/out"}
	if sound {
		args = append(args, "--link-unsound-jumps-to-all-jumpdest")
	}

	dockerArgs := []string{"run", "--rm",
		"-v", fmt.Sprintf("%s:/out", tmpDir),
		"local/evm-lisa:latest"}
	dockerArgs = append(dockerArgs, args...)

	cmd := exec.Command("docker", dockerArgs...)

	_, err = cmd.CombinedOutput()
	if err != nil {
		return nil, "", fmt.Errorf("evmlisa execution failed: %w", err)
	}

	// Find results.json and CFG.dot in temp output.
	// EVMLiSA generates CFG.dot (basic-block CFG) via generateCFGWithBasicBlocks().
	// LiSA framework also generates instruction-level .dot files when dumpResults=true.
	// We MUST pick CFG.dot — the instruction-level DOT is a different graph
	// space and produces inflated block/edge counts.
	var resultsPath string
	var cfgDotContent string

	filepath.Walk(tmpDir, func(path string, info os.FileInfo, err error) error {
		if err != nil {
			return err
		}
		if info.Name() == "results.json" {
			resultsPath = path
		}
		// Only collect CFG.dot — skip LiSA's instruction-level DOT files
		if info.Name() == "CFG.dot" {
			dotData, err := os.ReadFile(path)
			if err == nil {
				cfgDotContent = string(dotData)
			}
		}
		return nil
	})

	if resultsPath == "" {
		return nil, "", fmt.Errorf("results.json not found in evmlisa output")
	}

	resultsData, err := os.ReadFile(resultsPath)
	if err != nil {
		return nil, "", err
	}

	var evmlisaOut evmLisaOutput
	if err := json.Unmarshal(resultsData, &evmlisaOut); err != nil {
		return nil, "", fmt.Errorf("unmarshal results.json: %w", err)
	}

	return &evmlisaOut, cfgDotContent, nil
}

// countBlocksEdgesFromOutput counts blocks, edges, and provably dead blocks
// directly from evmLisaOutput. Dead blocks (JUMP/JUMPI with no outgoing edges)
// are still counted in Blocks — they are part of the CFG, even if EVMLiSA
// considers them unreachable under its analysis.
func countBlocksEdgesFromOutput(out *evmLisaOutput) DOTSectionMetrics {
	if out == nil {
		return DOTSectionMetrics{}
	}

	m := DOTSectionMetrics{
		Blocks: len(out.BasicBlocks),
	}

	for _, block := range out.BasicBlocks {
		m.Edges += len(block.OutgoingEdges)
		for _, edge := range block.OutgoingEdges {
			target := 0
			if edge.Target != nil {
				target = *edge.Target
			}
			m.EdgeList = append(m.EdgeList, DOTEdge{
				Source:   block.ID,
				Target:   target,
				EdgeType: "unconditional",
			})
		}
		if len(block.OutgoingEdges) == 0 && (block.LastInstr == "JUMP" || block.LastInstr == "JUMPI") {
			m.DeadBlocks++
		}
	}

	return m
}

// ExtractEvmLisaDotMetrics runs evmlisa on both constructor and runtime bytecode,
// strips legend from DOT output, saves cleaned DOT files, returns block/edge counts.
// When sound is true, adds --link-unsound-jumps-to-all-jumpdest for over-approximate CFG.
// DOT files for sound mode go to cfg_evmlisa_sound/ subdirectory.
func ExtractEvmLisaDotMetrics(dataDir, chain, address, contractName string, sound bool) (*EvmLisaDotMetrics, error) {
	contractDir := filepath.Join(dataDir, chain, strings.ToLower(address))
	cfgSubdir := "cfg_evmlisa"
	if sound {
		cfgSubdir = "cfg_evmlisa_sound"
	}
	cfgDir := filepath.Join(contractDir, cfgSubdir)

	if err := os.MkdirAll(cfgDir, 0755); err != nil {
		return nil, err
	}

	creationBytecode, deployedBytecode, err := extractBytecodes(dataDir, chain, address, contractName)
	if err != nil {
		return nil, err
	}

	// Run evmlisa on both bytecodes — capture parsed output for block/edge counts
	creationOut, creationDot, err := runEvmLisaWithDot(creationBytecode, sound)
	if err != nil {
		return nil, fmt.Errorf("evmlisa constructor: %w", err)
	}

	deployedOut, deployedDot, err := runEvmLisaWithDot(deployedBytecode, sound)
	if err != nil {
		return nil, fmt.Errorf("evmlisa deployed: %w", err)
	}

	// Strip legend subgraph from DOT content before saving
	creationDotClean, err := StripLegendFromDot([]byte(creationDot))
	if err != nil {
		log.Printf("warn: failed to strip legend from constructor dot: %v", err)
		creationDotClean = creationDot
	}

	deployedDotClean, err := StripLegendFromDot([]byte(deployedDot))
	if err != nil {
		log.Printf("warn: failed to strip legend from runtime dot: %v", err)
		deployedDotClean = deployedDot
	}

	// Save cleaned DOT files
	if creationDotClean != "" {
		if err := os.WriteFile(filepath.Join(cfgDir, "constructor.dot"), []byte(creationDotClean), 0644); err != nil {
			log.Printf("warn: failed to write constructor.dot: %v", err)
		}
	}

	if deployedDotClean != "" {
		if err := os.WriteFile(filepath.Join(cfgDir, "runtime.dot"), []byte(deployedDotClean), 0644); err != nil {
			log.Printf("warn: failed to write runtime.dot: %v", err)
		}
	}

	// Count blocks/edges directly from evmLisaOutput (not from DOT parsing).
	// DOT files saved above are for visual reference only.
	metrics := &EvmLisaDotMetrics{
		Contract:    contractName,
		Source:      "evmlisa",
		Sound:       sound,
		Constructor: countBlocksEdgesFromOutput(creationOut),
		Runtime:     countBlocksEdgesFromOutput(deployedOut),
	}

	return metrics, nil
}
