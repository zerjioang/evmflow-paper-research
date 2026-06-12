# CFG Ground-Truth Comparison Execution Guide

This guide explains how to execute the complete CFG comparison pipeline using existing smart contract samples.

## Prerequisites

- Docker: `local/evm-lisa:latest` and `local/paper:latest` images must be built and available
- solc-select: Version manager for Solidity compiler
- Go 1.20+
- Built binary: `./dist/cfg-ground-truth`

## Quick Start

### 1. Build the binary

```bash
go build -o dist/cfg-ground-truth .
```

### 2. Import contracts from local directory

For a directory like `samples/` containing `.sol` files:

```bash
./dist/cfg-ground-truth sync \
  --local-dir ./samples \
  --chain demo \
  --data-dir ./analysis-results
```

**Output:** Creates `analysis-results/demo/` directory with contract subdirectories.

### 3. Run full pipeline

Executes all phases: compile → evmlisa → evmflow → compare

```bash
./dist/cfg-ground-truth analyze \
  --phase all \
  --chain demo \
  --data-dir ./analysis-results
```

Or run individual phases:

```bash
# Compile only
./dist/cfg-ground-truth analyze --phase compile --chain demo --data-dir ./analysis-results

# EvmLisa CFG extraction
./dist/cfg-ground-truth analyze --phase evmlisa --chain demo --data-dir ./analysis-results

# EvmFlow/Paper CFG extraction  
./dist/cfg-ground-truth analyze --phase evmflow --chain demo --data-dir ./analysis-results

# Compare CFGs
./dist/cfg-ground-truth analyze --phase compare --chain demo --data-dir ./analysis-results
```

### 4. View results

```bash
# Per-contract status
./dist/cfg-ground-truth status --chain demo --data-dir ./analysis-results

# Aggregate summary statistics (paper-ready)
./dist/cfg-ground-truth summary --chain demo --data-dir ./analysis-results

	# Quality threshold frequency counts
	./dist/cfg-ground-truth precision --chain demo --data-dir ./analysis-results


	./dist/cfg-ground-truth outliers --chain demo --data-dir ./analysis-results

# Comparison results table
./dist/cfg-ground-truth results --chain demo --data-dir ./analysis-results

# Per-contract metrics
cat analysis-results/demo/<contract-id>/benchmark_metadata.json | jq .

# CFG comparison results
cat analysis-results/demo/<contract-id>/cfg_comparison.json | jq .
```

## Comparison Results Table

The `results` command displays a summary table of CFG comparison metrics across all analyzed contracts:

```bash
./dist/cfg-ground-truth results --chain demo --data-dir ./analysis-results
```

**Output columns:**

| Column | Description |
|--------|-------------|
| `CONTRACT` | Contract address/ID |
| `EVMLISA_BLOCKS` | Number of basic blocks in evmlisa CFG |
| `EVMLISA_EDGES` | Number of edges in evmlisa CFG |
| `EVMFLOW_BLOCKS` | Number of blocks in evmflow CFG |
| `EVMFLOW_EDGES` | Number of edges in evmflow CFG |
| `MATCHED` | Edges found in both tools |
| `SPURIOUS` | Edges in evmflow but not evmlisa (false positives) |
| `MISSING` | Edges in evmlisa but not evmflow (false negatives) |
| `PRECISION` | Matched / EVMFLOW_EDGES (correctness of evmflow) |
| `RECALL` | Matched / EVMLISA_EDGES (completeness of evmflow) |
| `F1_SCORE` | Harmonic mean of precision and recall |
| `JACCARD` | Intersection over union similarity metric |

**Example output:**

```
CONTRACT                      EVMLISA_BLOCKS  EVMLISA_EDGES  EVMFLOW_BLOCKS  EVMFLOW_EDGES  MATCHED  SPURIOUS  MISSING  PRECISION  RECALL  F1_SCORE  JACCARD
01-2tx-contract-drain_sample  19              15             18              18             15       3         0        0.833      1.000   0.909     0.833
uniswap-v2-router             42              38             41              40             37       3         1        0.925      0.974   0.948     0.901

## Aggregate Summary Statistics

The `summary` command computes paper-ready aggregate metrics across all analyzed contracts:

```bash
./dist/cfg-ground-truth summary --chain demo --data-dir ./results
```

Computes mean, median, stddev, min, max for each metric. Separates normal and sound baselines. 
Automatically excludes outliers via MAD (Median Absolute Deviation) on F1 score.

**Key metrics:** EvmFlowPrecision, EvmFlowRecall, EvmFlowF1, Jaccard, EvmLisaEdges, EvmFlowEdges, 
EvmFlowSpurious, EvmFlowMissing.

See `docs/summary-command.md` for full documentation.

## Outlier Analysis

The `outliers` command shows detailed per-contract outlier detection:

```bash
./dist/cfg-ground-truth outliers --chain demo --data-dir ./results
```

Uses MAD (Median Absolute Deviation) on F1 score to flag statistical outliers.
Shows per-contract F1, deviation from median, outlier status, and edge metrics
for both normal and sound baselines.

See `docs/outliers-command.md` for full documentation.

## Quality Threshold Frequencies

The `precision` command shows frequency counts of contracts meeting quality thresholds:

```bash
./dist/cfg-ground-truth precision --chain demo --data-dir ./results
```

Shows % of contracts with Missing=0, Recall=1, Precision≥0.8, Precision≥0.9, F1≥0.9.
Discrete "X% of contracts achieve Y" format — more convincing for reviewers than means.

See `docs/precision-command.md` for full documentation.


## Output Structure

```
analysis-results/
└── demo/
    └── <contract-id>/
        ├── metadata.json                 # Contract metadata
        ├── standard-input.json          # solc standard JSON input
        ├── source/                      # Original .sol files
        ├── compilation/
        │   ├── artifacts.json           # solc output
        │   └── asm.json                 # Assembly output
        ├── evmlisa_cfg.json             # EvmLisa CFG from DOT (ground truth)
        ├── cfg_evmlisa/
        │   ├── constructor.dot          # Cleaned EvmLisa constructor graph (legend stripped)
        │   └── runtime.dot              # Cleaned EvmLisa runtime graph (legend stripped)
        ├── evmflow_output.json          # EvmFlow/Paper analysis output
        ├── cfg_evmflow/
        │   ├── constructor.dot          # EvmFlow constructor graph
        │   └── runtime.dot              # EvmFlow runtime graph
        ├── cfg_comparison.json          # Comparison metrics
        ├── benchmark_metadata.json      # Reproducibility metadata
        └── evmlisa.log                  # EvmLisa execution logs
```

## Benchmark Metadata

Each contract generates `benchmark_metadata.json` with:

```json
{
  "tool_version": "1.0.0",
  "timestamp": "2026-06-08T14:34:27Z",
  "contract": {
    "address": "contract-id",
    "name": "ContractName",
    "source_file": "path/to/Contract.sol"
  },
  "evmlisa": {
    "config": { "flags": [...] },
    "constructor_cfg": {
      "blocks": 3,
      "edges": 2,
      "total_instructions": 40
    },
    "runtime_cfg": {
      "blocks": 16,
      "edges": 15,
      "total_instructions": 161
    }
  }
}
```

## CFG Comparison Metrics

`cfg_comparison.json` contains per-section edge comparison:

```json
{
  "constructor": {
    "tool1_edges": 16,
    "tool2_edges": 18,
    "matched_edges": 15,
    "spurious_edges": 3,    # in evmflow but not evmlisa
    "missing_edges": 1,     # in evmlisa but not evmflow
    "precision": 0.833,
    "recall": 0.938,
    "f1_score": 0.883,
    "jaccard": 0.789
  },
  "runtime": { ... },
  "aggregated": { ... }
}
```

## Example: SmartBugs Dataset

Import SmartBugs curated dataset:

```bash
# Download or clone SmartBugs if not available
# https://github.com/smartbugs/smartbugs

# Import contracts
./dist/cfg-ground-truth sync \
  --local-dir ./smartbugs/contracts \
  --chain smartbugs \
  --data-dir ./results

# Run analysis
./dist/cfg-ground-truth analyze \
  --phase all \
  --chain smartbugs \
  --data-dir ./results

# View comparison results table
./dist/cfg-ground-truth results --chain smartbugs --data-dir ./results

# Extract metrics for paper
ls -1 results/smartbugs/ | while read contract; do
  echo "=== $contract ==="
  jq '.aggregated' results/smartbugs/$contract/cfg_comparison.json
done
```

## Configuration Variables

| Flag | Default | Purpose |
|------|---------|---------|
| `--local-dir` | - | Source directory for .sol files |
| `--chain` | `ethereum` | Dataset namespace (arbitrary for local) |
| `--data-dir` | `data` | Root output directory |
| `--phase` | `all` | Pipeline phase: compile, evmlisa, evmflow, compare |

## Troubleshooting

### Docker images not found
```bash
# Verify images exist
docker images | grep -E "evm-lisa|paper"

# If missing, rebuild from source
docker build -t local/evm-lisa:latest .
docker build -t local/paper:latest .
```

### Solc version not available
```bash
# Install specific version via solc-select
solc-select install 0.8.20
solc-select use 0.8.20
```

### Contract compilation fails
- Check `analysis-results/<chain>/<contract>/compilation/artifacts.json` for errors
- Verify `standard-input.json` contains valid solidity
- Ensure compiler version from pragma matches available solc

### EvmLisa/EvmFlow hangs
- Docker resource limits may be too strict
- Bytecode size may be excessive
- Check Docker logs: `docker logs <container-id>`

## Paper Evaluation Workflow

For Q1 tier evaluation paper:

```bash
# 1. Import dataset
./dist/cfg-ground-truth sync --local-dir ./dataset --chain eval --data-dir ./paper-results

# 2. Run full analysis
./dist/cfg-ground-truth analyze --phase all --chain eval --data-dir ./paper-results

# 3. Extract comparison results
cd paper-results/eval
for contract in */; do
  echo "$contract" >> /tmp/results.csv
  jq -r '[.aggregated.matched_edges, .aggregated.spurious_edges, .aggregated.missing_edges, .aggregated.precision, .aggregated.recall, .aggregated.f1_score] | @csv' ${contract}cfg_comparison.json >> /tmp/results.csv
done

# 4. Verify reproducibility
cat /tmp/results.csv
```

## Output Files for Paper

Generate comprehensive benchmarking results:

1. **Metadata**: `benchmark_metadata.json` per contract
   - Tool versions, Docker images, flags used
   - Bytecode sizes, compilation time
   - CFG block/edge/instruction counts

2. **Comparison metrics**: `cfg_comparison.json` per contract
   - Edge-level precision/recall/F1/Jaccard
   - Per-section (constructor, runtime, aggregated)
   - Spurious and missing edge counts

3. **CFG graphs**: `.dot` files in `cfg_evmlisa/` and `cfg_evmflow/`
   - Can be visualized: `dot -Tpng graph.dot -o graph.png`
   - Useful for qualitative evaluation

## Reproducibility Guarantees

All pipeline inputs and outputs recorded for reproducibility:

- ✅ Source files and pragma versions
- ✅ Compiler version and flags (solc)
- ✅ EvmLisa Docker image and command-line flags
- ✅ EvmFlow/Paper Docker image and command-line flags
- ✅ Execution timestamps and durations
- ✅ CFG metrics (blocks, edges, instructions)
- ✅ Comparison results (matched, spurious, missing edges)

Run the same command on the same dataset to reproduce identical results.
