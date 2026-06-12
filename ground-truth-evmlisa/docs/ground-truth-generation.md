# Ground Truth Dataset Generation & CFG Tool Evaluation

Complete workflow to execute analysis pipeline, generate ground truth dataset, and measure CFG extraction tool precision/recall.

## Overview

Ground truth is established by comparing two independent CFG extraction methods:
- **Source CFG** — Extracted from Solidity source code (Slither tool)
- **Bytecode CFG** — Extracted from EVM bytecode (solc assembly output)

Differences between them reveal:
- **Matching edges** — Both tools agree (high confidence)
- **Missing edges** — Bytecode CFG missed them (bytecode extraction incomplete)
- **Spurious edges** — Bytecode CFG created them (bytecode extraction over-complete)

Metrics computed:
- **Precision** = Matched / (Matched + Spurious)
- **Recall** = Matched / (Matched + Missing)
- **F1 Score** = 2 * (Precision * Recall) / (Precision + Recall)
- **Jaccard** = Matched / (Matched + Missing + Spurious)

## Step-by-Step Workflow

### 1. Download Contracts

```bash
./etherscan-go download --csv contracts.csv
```

Downloads verified contracts from Etherscan, stores in `data/ethereum/<address>/`:
- `standard-input.json` — Solidity compilation input
- `metadata.json` — Contract metadata
- `source/` — Individual .sol files
- `abi.json`, `bytecode.hex`, `deployed_bytecode.hex`

**Result:** State database marks as `downloaded=1`

### 2. Compile Contracts

```bash
./etherscan-go analyze --phase compile
```

Compiles all downloaded contracts with correct solc version.

**What happens:**
- Reads `standard-input.json`
- Normalizes compiler version (from metadata, fallback to pragma)
- Locates solc binary (via solc-select)
- Runs `solc --standard-json`
- Writes `compilation/artifacts.json`

**Result:** State database marks as `compiled=1` on success

**Output:** Compiler errors logged to stdout with details:
```
[compile] 440 contracts pending
[compile] OK 0x082ab789...
[compile] FAIL 0x58a202f5... : Invalid EVM version requested
[compile] SKIP 0x0ab42687... : v0.8.27 not found
```

**Ground truth note:** Compilation baseline establishes which contracts are compilable. Failed compiles are skipped from ground truth.

### 3. Extract Source CFG (Slither)

```bash
./etherscan-go analyze --phase slither
```

Extracts control flow graphs from Solidity source code.

**What happens:**
- For each compiled contract
- Runs `slither <contract_name>` to extract CFG
- Parses output into function-level CFGs
- Records per-function: blocks, edges, block types

**Outputs:** `evmlisa_cfg.json` per contract (from parsed DOT) with:
```json
{
  "contract": "ContractName",
  "source": "slither",
  "functions": [
    {
      "name": "transfer",
      "visibility": "public",
      "blocks": [...],      // AST/source-level blocks
      "edges": [...]        // Edges between blocks
    }
  ]
}
```

**Ground truth note:** Slither CFG is **source of truth** for expected behavior (based on Solidity source semantics).

Metrics tracked per function:
- `SourceEdges` = number of edges in source CFG

### 4. Extract Bytecode CFG

```bash
./etherscan-go analyze --phase bytecode
```

Extracts control flow graphs from EVM bytecode using solc assembly.

**What happens:**
- For each compiled contract
- Runs `solc --asm-json` on `standard-input.json`
- Parses EVM bytecode into basic blocks
- Tracks PC (program counter) ranges
- Identifies jumps (JUMP, JUMPI) and resolutions

**Outputs:** `bytecode_cfg.json` per contract with:
```json
{
  "contract": "ContractName",
  "source": "bytecode",
  "functions": [
    {
      "name": "transfer",
      "entry_pc": 1234,
      "blocks": [...],      // EVM basic blocks (PC ranges)
      "edges": [...]        // Edges (JUMP/JUMPI/fallthrough)
    }
  ],
  "unresolved_jumps": [...]  // JUMPs we couldn't statically resolve
}
```

**Ground truth note:** Bytecode CFG is the **candidate tool output** being evaluated against source truth.

Metrics tracked per function:
- `BytecodeEdges` = number of edges in bytecode CFG
- `UnresolvedJumps` = JUMP instructions we couldn't resolve (quality indicator)

### 5. Compare & Generate Metrics

```bash
./etherscan-go analyze --phase compare
```

Compares source CFG against bytecode CFG, generates metrics.

**What happens:**
- Reads both `evmlisa_cfg.json` and `bytecode_cfg.json`
- Aligns functions by name
- Maps source blocks to bytecode blocks
- Counts matched, missing, spurious edges
- Computes precision/recall/F1/Jaccard per function and aggregate

**Outputs per contract:**

**`comparison.json`** — Detailed edge-by-edge comparison:
```json
{
  "contract": "ContractName",
  "address": "0x...",
  "source_edges": 45,           // Total edges in source CFG
  "bytecode_edges": 48,         // Total edges in bytecode CFG
  "matched": 42,                // Edges both methods agree on
  "missing": 3,                 // Edges source has, bytecode missed
  "spurious": 6,                // Edges bytecode has, source doesn't
  "precision": 0.875,           // matched / (matched + spurious)
  "recall": 0.933,              // matched / (matched + missing)
  "f1_score": 0.903,            // Harmonic mean of precision/recall
  "jaccard": 0.821,             // matched / (matched + missing + spurious)
  "per_function": [
    {
      "name": "transfer",
      "source_edges": 12,
      "bytecode_edges": 14,
      "matched": 11,
      "missing": 1,
      "spurious": 3,
      "precision": 0.786,
      "recall": 0.917,
      "f1_score": 0.847,
      ...
    }
  ]
}
```

**`metrics.json`** — Aggregated statistics:
```json
{
  "contract": "ContractName",
  "address": "0x...",
  "total_functions": 8,         // Total functions analyzed
  "total_source_edges": 45,     // Sum of source edges across all functions
  "total_bytecode_edges": 48,
  "matched": 42,
  "missing": 3,
  "spurious": 6,
  "precision": 0.875,
  "recall": 0.933,
  "f1_score": 0.903,
  "jaccard": 0.821
}
```

**Global metrics** — Updated in `data/<chain>/metrics/aggregate.json`:
- Aggregates across all contracts
- Tracks distribution of precision/recall scores
- Identifies patterns (e.g., "functions with loops have 10% lower recall")

### 6. Run Full Pipeline

```bash
./etherscan-go analyze --phase all
```

Runs all phases in sequence: compile → slither → bytecode → compare.

Stops on first error. Logs progress:
```
2026/06/07 14:11:27 [compile] 440 contracts pending
2026/06/07 14:11:27 [compile] OK 0x082ab789...
2026/06/07 14:11:28 [slither] 425 contracts pending
2026/06/07 14:11:28 [slither] OK 0x082ab789... (8 functions)
2026/06/07 14:12:45 [bytecode] 425 contracts pending
2026/06/07 14:12:45 [bytecode] OK 0x082ab789... (unresolved: 2)
2026/06/07 14:12:46 [compare] 425 contracts pending
2026/06/07 14:12:46 [compare] OK 0x082ab789... precision=0.875 recall=0.933 f1=0.903
```

## Metrics Reference

### Per-Function Metrics

For each function, `comparison.json` includes:

| Metric | Formula | Meaning |
|--------|---------|---------|
| `source_edges` | Count | Edges in source CFG (expected/ground truth) |
| `bytecode_edges` | Count | Edges in bytecode CFG (candidate) |
| `matched` | Count | Edges both methods found |
| `missing` | Count | Edges source found, bytecode missed (false negatives) |
| `spurious` | Count | Edges bytecode found, source didn't (false positives) |
| `precision` | matched / (matched + spurious) | % of bytecode edges correct |
| `recall` | matched / (matched + missing) | % of source edges found by bytecode |
| `f1_score` | 2 * P*R / (P+R) | Harmonic mean (0-1, higher=better) |
| `jaccard` | matched / (matched + missing + spurious) | Set similarity (0-1) |

### Contract-Level Aggregation

**`metrics.json`** sums across all functions:

```json
{
  "total_functions": 42,           // Functions in contract
  "total_source_edges": 234,       // Sum of all source_edges
  "total_bytecode_edges": 251,     // Sum of all bytecode_edges
  "matched": 218,                  // Sum of matched
  "missing": 16,                   // Sum of missing
  "spurious": 33                   // Sum of spurious
}
```

Aggregate metrics recalculated:
```
precision = 218 / (218 + 33) = 0.868
recall = 218 / (218 + 16) = 0.931
f1 = 2 * 0.868 * 0.931 / (0.868 + 0.931) = 0.899
jaccard = 218 / (218 + 16 + 33) = 0.838
```

## Analysis Queries

### Find contracts with low precision (bytecode over-generates)

```bash
jq '.[] | select(.precision < 0.8) | {address, precision, spurious}' \
  data/ethereum/metrics/comparison_*.json
```

### Find contracts with low recall (bytecode under-generates)

```bash
jq '.[] | select(.recall < 0.8) | {address, recall, missing}' \
  data/ethereum/metrics/comparison_*.json
```

### Functions with unresolved jumps (quality indicator)

From `comparison.json`:
```json
"unresolved_jumps": [
  {
    "pc": 1234,
    "opcode": "JUMP",
    "function": "complexLogic",
    "reason": "target not constant"
  }
]
```

High unresolved jumps in a function indicate:
- Dynamic JUMP (computed target)
- Likely indicates indirect calls or complex control flow
- Lower bytecode precision expected

### Distribution analysis

```bash
# Precision distribution across all contracts
jq -r '.precision' data/ethereum/metrics/comparison_*.json | \
  awk '{sum+=$1; n++} END {
    print "Mean precision: " sum/n
  }'

# Contracts by precision tier
jq '.[] | {address, precision} | 
  if .precision >= 0.9 then "excellent"
  elif .precision >= 0.8 then "good"
  elif .precision >= 0.7 then "fair"
  else "poor" end' \
  data/ethereum/metrics/comparison_*.json | sort | uniq -c
```

## Ground Truth Validation

Once dataset is generated, validate quality:

1. **Spot-check high-precision contracts** — Manually inspect CFG for correctness
2. **Analyze low-precision contracts** — Identify systematic issues
3. **Track unresolved jumps** — Understand bytecode limitation boundaries
4. **Compare against reference tools** — Cross-validate with Mythril, IDA Pro, etc.

## Common Issues & Solutions

| Issue | Cause | Solution |
|-------|-------|----------|
| Compile fails | EVM version unsupported by binary | Install newer solc version |
| Slither fails | Syntax errors in source | Skip (data quality issue) |
| Bytecode CFG missing edges | Unresolved jumps | Document as bytecode limitation |
| Spurious edges | Over-approximation in bytecode | Investigate for optimization opportunity |

## Dataset Output Structure

```
data/ethereum/
├── metrics/
│   ├── aggregate.json              # Global stats across all contracts
│   ├── comparison_0x082ab789.json  # Per-contract comparison
│   └── comparison_0x58a202f5.json
│
└── <address>/
    ├── compilation/
    │   └── artifacts.json
    ├── evmlisa_cfg.json            # Source truth from DOT
    ├── cfg_evmlisa/
    │   ├── constructor.dot          # Cleaned EvmLisa graph (legend stripped)
    │   └── runtime.dot              # Cleaned EvmLisa graph (legend stripped)
    ├── bytecode_cfg.json           # Candidate output
    ├── comparison.json             # Detailed comparison
    └── metrics.json                # Contract-level aggregate
```

## Export for External Analysis

Generate CSV for spreadsheet analysis:

```bash
jq -r '.[] | [.address, .total_functions, .precision, .recall, .f1_score, .missing, .spurious] | @csv' \
  data/ethereum/metrics/comparison_*.json > analysis_results.csv
```

Headers:
```
address,functions,precision,recall,f1_score,missing_edges,spurious_edges
```
