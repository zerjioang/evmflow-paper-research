# Summary Command

The `summary` command computes paper-ready aggregate statistics across all analyzed contracts. It produces mean, median, standard deviation, minimum, and maximum for each metric, separated by baseline (normal and sound).

## Overview

```bash
./cfg-ground-truth summary --chain demo --data-dir ./results
```

## Aggregation Methodology

### Data Source

Reads `cfg_comparison.json` and `cfg_comparison_sound.json` from each contract directory. Only the **runtime** section is aggregated — constructor CFGs are typically small and uninteresting for comparison.

### Metrics Computed

| Metric | Description |
|--------|-------------|
| `EvmLisaBlocks` | Basic blocks in EVMLiSA CFG (ground truth) |
| `EvmLisaEdges` | Edges in EVMLiSA CFG |
| `EvmFlowBlocks` | Basic blocks in EvmFlow CFG (tool under evaluation) |
| `EvmFlowEdges` | Edges in EvmFlow CFG |
| `EvmLisaDeadBlocks` | Blocks ending in JUMP/JUMPI with no outgoing edges |
| `EvmFlowPrecision` | EvmFlowMatched / EvmFlowEdges |
| `EvmFlowRecall` | EvmFlowMatched / EvmLisaEdges |
| `EvmFlowF1` | Harmonic mean of precision and recall |
| `Jaccard` | Intersection-over-union similarity |
| `EvmFlowMatched` | Edges present in both tools |
| `EvmFlowSpurious` | Edges in EvmFlow but not EVMLiSA |
| `EvmFlowMissing` | Edges in EVMLiSA but not EvmFlow |

### Statistics

For each metric, the following aggregates are computed across all non-outlier contracts:

- **Mean** — arithmetic mean
- **Median** — 50th percentile
- **StdDev** — sample standard deviation (N-1)
- **Min** — minimum value
- **Max** — maximum value

### Outlier Detection

Outliers are detected automatically using **MAD (Median Absolute Deviation)** on the F1 score:

1. Compute median F1 across all contracts
2. Compute MAD = median(|F1_i − median_F1|)
3. Flag as outlier if |F1_i − median_F1| > 3.5 × MAD

A threshold of 3.5 × MAD is conservative — it only excludes extreme deviations. Both baselines (normal and sound) are tested independently. A contract excluded from normal may still be included in sound, and vice versa.

Excluded contracts are printed below the table.

### Baselines

- **Normal**: EVMLiSA without `--link-unsound-jumps-to-all-jumpdest` flag
- **Sound**: EVMLiSA with `--link-unsound-jumps-to-all-jumpdest` flag (over-approximate CFG)

Each baseline is aggregated independently with its own outlier detection.

## Example Output

```
=== Runtime Aggregate Metrics ===

METRIC             normal (n=6)                                sound (n=7)
                   Mean     Median  StdDev  Min    Max         Mean    Median  StdDev  Min    Max
EvmLisaBlocks      20       14      10.9    10     35          23      14      13.7    10     45
EvmLisaEdges       19       13      10.9    9      34          24      13      17.2    9      56
EvmFlowBlocks      22       16      12.0    11     38          27      16      17.6    11     58
EvmFlowEdges       22       16      13.0    11     42          29      16      21.5    11     70
EvmLisaDeadBlocks  3        2       1.8     2      6           4       2       2.5     2      8
EvmFlowPrecision   0.828    0.815   0.024   0.810  0.861       0.820   0.812   0.019   0.800  0.857
EvmFlowRecall      1.000    1.000   0.000   1.000  1.000       1.000   1.000   0.000   1.000  1.000
EvmFlowF1          0.906    0.898   0.014   0.895  0.925       0.901   0.897   0.011   0.889  0.923
Jaccard            0.828    0.815   0.024   0.810  0.861       0.820   0.812   0.019   0.800  0.857
EvmFlowMatched     19       13      10.9    9      34          24      13      17.2    9      56
EvmFlowSpurious    4        3       2.3     2      8           5       3       4.4     2      14
EvmFlowMissing     0        0       0.0     0      0           0       0       0.0     0      0

Excluded outliers (normal): [0x4e73... 0xec32...]
Excluded outliers (sound): [0xec32...]
```

## Usage with Paper

For inclusion in a paper, present key metrics as Mean ± StdDev:

| Metric | Normal | Sound |
|--------|--------|-------|
| EvmFlowPrecision | 0.828 ± 0.024 | 0.820 ± 0.019 |
| EvmFlowRecall | 1.000 ± 0.000 | 1.000 ± 0.000 |
| EvmFlowF1 | 0.906 ± 0.014 | 0.901 ± 0.011 |
| Jaccard | 0.828 ± 0.024 | 0.820 ± 0.019 |

## Flags

| Flag | Default | Purpose |
|------|---------|---------|
| `--chain` | `ethereum` | Dataset namespace |
| `--data-dir` | `data` | Root directory with contract data |
