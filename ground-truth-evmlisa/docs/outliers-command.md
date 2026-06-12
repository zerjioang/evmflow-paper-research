# Outliers Command

The `outliers` command shows detailed outlier analysis for all analyzed contracts. It detects statistical outliers using MAD (Median Absolute Deviation) on F1 score and displays per-contract deviation metrics.

## Overview

```bash
./cfg-ground-truth outliers --chain demo --data-dir ./results
```

## Detection Method

### MAD (Median Absolute Deviation)

1. Compute **median F1** across all contracts
2. Compute **MAD** = median(|F1_i − median_F1|)
3. Flag as outlier if |F1_i − median_F1| > **3.5 × MAD**

Threshold of 3.5 × MAD is conservative — only extreme deviations are flagged. This method is robust for datasets of any size and does not assume normality.

Two baselines are analyzed independently:
- **Normal**: EVMLiSA without `--link-unsound-jumps-to-all-jumpdest`
- **Sound**: EVMLiSA with `--link-unsound-jumps-to-all-jumpdest`

A contract may be an outlier in one baseline but not the other.

## Output Columns

| Column | Description |
|--------|-------------|
| `CONTRACT` | Contract address/ID |
| `F1` | EvmFlow F1 score (harmonic mean of precision and recall) |
| `DEVIATION` | Absolute deviation from median F1 |
| `STATUS` | `ok` or `OUTLIER` |
| `EvmLisaEdges` | Edges in EVMLiSA CFG |
| `EvmFlowEdges` | Edges in EvmFlow CFG |
| `Matched` | Edges present in both tools |
| `Spurious` | Edges in EvmFlow but not EVMLiSA |
| `Missing` | Edges in EVMLiSA but not EvmFlow |
| `Dead` | EVMLiSA blocks with JUMP/JUMPI and no outgoing edges |

## Example Output

```
=== Normal Baseline (n=125) ===
Median F1: 0.909  MAD: 0.022  Threshold: 0.077 (3.5 × MAD)

CONTRACT                                          F1     DEVIATION  STATUS   EvmLisaEdges  EvmFlowEdges  Matched  Spurious  Missing  Dead
0x4e73b32ed6c35f570686b89848e5f39f20ecc106        0.511  0.398      OUTLIER  24            70            24       46        0        5
dataset_access_control_mapping_write               0.897  0.013      ok       39            48            39       9         0        7
dataset_access_control_multiowned_vulnerable       0.986  0.077      OUTLIER  36            37            36       1         0        4
dataset_arithmetic_bectoken                        0.746  0.163      OUTLIER  22            37            22       15        0        3
dataset_arithmetic_insecure_transfer               1.000  0.091      OUTLIER  15            15            15       0         0        0

Outliers: 4 / 125
```

## Interpretation

- **High deviation + low F1**: Contract has fundamentally different CFG structure (e.g., 0x4e73 reentrancy with many spurious edges). Correctly excluded.
- **High deviation + high F1**: Perfect recall but unusually small/large edge counts. May indicate test-only or trivial contracts.
- **Low deviation**: Contract is consistent with the dataset median. Included in aggregate statistics.

## Relationship with Summary

The `summary` command automatically excludes contracts flagged as outliers by this same MAD method. Use `outliers` to:
1. See which contracts are excluded from aggregate statistics
2. Understand why specific contracts deviate
3. Decide whether to adjust the MAD threshold or manually include/exclude contracts

## Flags

| Flag | Default | Purpose |
|------|---------|---------|
| `--chain` | `ethereum` | Dataset namespace |
| `--data-dir` | `data` | Root directory with contract data |
