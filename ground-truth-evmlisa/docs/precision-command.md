# Precision Command

The `precision` command shows frequency counts of contracts meeting key quality thresholds. Output is reviewer-ready: discrete "X% of contracts achieve Y" format, more convincing than means and standard deviations.

## Overview

```bash
./cfg-ground-truth precision --chain demo --data-dir ./results
```

## Thresholds

| Metric | Meaning |
|--------|---------|
| `Missing = 0` | No edges in EVMLiSA that EvmFlow fails to detect |
| `Recall = 1` | EvmFlow captures all EVMLiSA edges |
| `Precision ≥ 0.8` | At least 80% of EvmFlow edges are also in EVMLiSA |
| `Precision ≥ 0.9` | At least 90% of EvmFlow edges are also in EVMLiSA |
| `F1 ≥ 0.8` | Harmonic mean of precision and recall ≥ 0.8 |
| `F1 ≥ 0.9` | Harmonic mean of precision and recall ≥ 0.9 |

## Outlier Removal

By default, outlier contracts are excluded using MAD (Median Absolute Deviation) on F1 score. Use `--remove-outliers=false` to include all contracts.

```bash
# Include all contracts (including outliers)
./cfg-ground-truth precision --chain demo --data-dir ./results --remove-outliers=false
```

## Example Output

```
=== Quality Thresholds (Runtime) ===
Outliers excluded: normal 34, sound 33

Metric           Normal (n=91)          Sound (n=92)
                 Count          %       Count         %
Missing = 0      91             100.0%  92            100.0%
Recall = 1       91             100.0%  92            100.0%
Precision ≥ 0.8  81             89.0%   81            88.0%
Precision ≥ 0.9  7              7.7%    5             5.4%
F1 ≥ 0.8         91             100.0%  92            100.0%
F1 ≥ 0.9         63             69.2%   61            66.3%
```

## Interpretation

- **Missing=0 at 100%**: EvmFlow never misses edges that EVMLiSA finds. Perfect recall across the board.
- **Recall=1 at 100%**: All EVMLiSA edges are matched by EvmFlow.
- **Precision≥0.8 at 89%**: Most contracts have ≤20% spurious edges in EvmFlow.
- **Precision≥0.9 at 7.7%**: Very few contracts reach this threshold — indicating EvmFlow typically produces 10-20% additional edges.
- **F1≥0.9 at 69%**: Strong overall agreement between tools.

## Flags

| Flag | Default | Purpose |
|------|---------|---------|
| `--chain` | `ethereum` | Dataset namespace |
| `--data-dir` | `data` | Root directory with contract data |
| `--remove-outliers` | `true` | Exclude outlier contracts via MAD on F1 |
