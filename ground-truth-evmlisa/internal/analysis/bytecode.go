package analysis

import (
	"fmt"
	"strconv"
	"strings"

	"github.com/evmflow-security/etherscan-go/internal/compiler"
)

var terminatorOpcodes = map[string]bool{
	"JUMP":         true,
	"JUMPI":        true,
	"STOP":         true,
	"RETURN":       true,
	"REVERT":       true,
	"INVALID":      true,
	"SELFDESTRUCT": true,
}

type rawBlock struct {
	startIdx int
	endIdx   int
	startPC  int
	endPC    int
	ops      []compiler.AsmOp
}

// ExtractBytecodeCFG builds a CFG from a solc --asm-json output.
func ExtractBytecodeCFG(asmOut compiler.AsmOutput, contractName string) (*CFG, error) {
	var ops []compiler.AsmOp
	found := false
	for _, contracts := range asmOut {
		for name, asmContract := range contracts {
			if name == contractName || strings.HasSuffix(name, ":"+contractName) {
				ops = asmContract.Code
				found = true
				break
			}
		}
		if found {
			break
		}
	}
	if !found {
		for _, contracts := range asmOut {
			for _, asmContract := range contracts {
				ops = asmContract.Code
				found = true
				break
			}
			if found {
				break
			}
		}
	}
	if !found || len(ops) == 0 {
		return nil, fmt.Errorf("no opcodes found for contract %q", contractName)
	}

	rawBlocks := buildRawBlocks(ops)
	blocks, edges := convertRawBlocks(rawBlocks)

	return &CFG{
		Contract: contractName,
		Source:   "bytecode",
		Blocks:   blocks,
		Edges:    edges,
	}, nil
}

func buildRawBlocks(ops []compiler.AsmOp) []rawBlock {
	leaders := findLeaders(ops)
	leaderSet := make(map[int]bool, len(leaders))
	for _, l := range leaders {
		leaderSet[l] = true
	}

	var blocks []rawBlock
	i := 0
	for i < len(ops) {
		if !leaderSet[i] {
			i++
			continue
		}
		start := i
		j := i + 1
		for j < len(ops) && !leaderSet[j] {
			if terminatorOpcodes[ops[j-1].Name] {
				break
			}
			j++
		}
		end := j - 1
		blockOps := make([]compiler.AsmOp, end-start+1)
		copy(blockOps, ops[start:end+1])
		blocks = append(blocks, rawBlock{
			startIdx: start,
			endIdx:   end,
			startPC:  pcAt(ops, start),
			endPC:    pcAt(ops, end),
			ops:      blockOps,
		})
		i = j
	}
	return blocks
}

func findLeaders(ops []compiler.AsmOp) []int {
	set := map[int]bool{0: true}
	for i, op := range ops {
		if op.Name == "JUMPDEST" {
			set[i] = true
		}
		if op.Name == "JUMPI" && i+1 < len(ops) {
			set[i+1] = true
		}
	}
	leaders := make([]int, 0, len(set))
	for l := range set {
		leaders = append(leaders, l)
	}
	for i := 0; i < len(leaders); i++ {
		for j := i + 1; j < len(leaders); j++ {
			if leaders[i] > leaders[j] {
				leaders[i], leaders[j] = leaders[j], leaders[i]
			}
		}
	}
	return leaders
}

func convertRawBlocks(rawBlocks []rawBlock) ([]Block, []Edge) {
	pcToIdx := map[int]int{}
	for i, rb := range rawBlocks {
		pcToIdx[rb.startPC] = i
	}

	var blocks []Block
	var edges []Edge

	for i, rb := range rawBlocks {
		lastOp := rb.ops[len(rb.ops)-1]
		terminator := "FALLTHROUGH"
		if terminatorOpcodes[lastOp.Name] {
			terminator = lastOp.Name
		}

		opcodeNames := make([]string, len(rb.ops))
		for j, op := range rb.ops {
			opcodeNames[j] = op.Name
		}

		blockType := "regular"
		if rb.startPC == 0 {
			blockType = "entry"
		}
		if terminator == "STOP" || terminator == "RETURN" || terminator == "REVERT" ||
			terminator == "INVALID" || terminator == "SELFDESTRUCT" {
			blockType = "exit"
		}

		blocks = append(blocks, Block{
			ID:         i,
			StartPC:    rb.startPC,
			EndPC:      rb.endPC,
			BlockType:  blockType,
			Terminator: terminator,
			Opcodes:    opcodeNames,
		})

		switch terminator {
		case "JUMP":
			target, reason := resolveJumpTargetFromRaw(rb.ops)
			if reason == "" {
				if toIdx, ok := pcToIdx[target]; ok {
					edges = append(edges, Edge{FromBlock: i, ToBlock: toIdx, FromPC: rb.endPC, ToPC: target, EdgeType: "unconditional", Resolved: true})
				}
			}

		case "JUMPI":
			target, reason := resolveJumpTargetFromRaw(rb.ops)
			if reason == "" {
				if toIdx, ok := pcToIdx[target]; ok {
					edges = append(edges, Edge{FromBlock: i, ToBlock: toIdx, FromPC: rb.endPC, ToPC: target, EdgeType: "true_branch", Resolved: true})
				}
			}
			if i+1 < len(rawBlocks) {
				edges = append(edges, Edge{FromBlock: i, ToBlock: i + 1, FromPC: rb.endPC, ToPC: rawBlocks[i+1].startPC, EdgeType: "false_branch", Resolved: true})
			}

		case "FALLTHROUGH":
			if i+1 < len(rawBlocks) {
				edges = append(edges, Edge{FromBlock: i, ToBlock: i + 1, FromPC: rb.endPC, ToPC: rawBlocks[i+1].startPC, EdgeType: "fallthrough", Resolved: true})
			}
		}
	}

	return blocks, edges
}

func resolveJumpTargetFromRaw(ops []compiler.AsmOp) (int, string) {
	for i := len(ops) - 2; i >= 0; i-- {
		op := ops[i]
		if strings.HasPrefix(op.Name, "PUSH") {
			if op.Value == "" {
				return 0, fmt.Sprintf("PUSH at index %d has no Value field", i)
			}
			target, err := parsePushValue(op.Value)
			if err != nil {
				return 0, fmt.Sprintf("parse PUSH value %q: %v", op.Value, err)
			}
			return target, ""
		}
		if terminatorOpcodes[op.Name] {
			break
		}
	}
	return 0, "no preceding PUSH found"
}

func parsePushValue(val string) (int, error) {
	val = strings.TrimPrefix(strings.TrimPrefix(val, "0x"), "0X")
	if val == "" {
		return 0, fmt.Errorf("empty value")
	}
	n, err := strconv.ParseInt(val, 16, 64)
	if err != nil {
		return 0, err
	}
	return int(n), nil
}

func pcAt(ops []compiler.AsmOp, i int) int {
	if i < len(ops) {
		return ops[i].Begin
	}
	return 0
}
