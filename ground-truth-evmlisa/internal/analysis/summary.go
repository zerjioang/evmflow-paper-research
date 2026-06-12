package analysis

import (
	"math"
	"sort"
)

// SummaryStats holds aggregate statistics for a single metric.
type SummaryStats struct {
	Mean   float64 `json:"mean"`
	Median float64 `json:"median"`
	StdDev float64 `json:"stddev"`
	Min    float64 `json:"min"`
	Max    float64 `json:"max"`
}

// BaselineSummary holds aggregate statistics grouped by metric name.
type BaselineSummary struct {
	Baseline string                  // "normal" or "sound"
	Metrics  map[string]SummaryStats // metric name -> stats
	Count    int                     // contracts included
	Excluded []string                // outlier contract IDs
}

// ComputeSummary computes aggregate stats across a slice of EdgeMetrics for
// one baseline. When removeOutliers is true, outliers are detected via MAD on F1
// and excluded from aggregate computation.
func ComputeSummary(baseline string, rows []ContractMetricsRow, removeOutliers bool) BaselineSummary {
	if len(rows) == 0 {
		return BaselineSummary{Baseline: baseline}
	}

	// Detect outliers via MAD on F1
	// Filter degenerate contracts: 0 edges on both tools = nothing to compare
	viable := make([]ContractMetricsRow, 0, len(rows))
	var degenerate []string
	for _, r := range rows {
		if r.Metrics.Tool1Edges == 0 && r.Metrics.Tool2Edges == 0 {
			degenerate = append(degenerate, r.Contract)
		} else {
			viable = append(viable, r)
		}
	}

	var excluded []string
	excluded = append(excluded, degenerate...)
	included := viable
	if removeOutliers {
		outlierIdx := DetectOutliersMAD(rows)
		included = make([]ContractMetricsRow, 0, len(rows))
		excluded = make([]string, 0)
		for i, r := range rows {
			if outlierIdx[i] {
				excluded = append(excluded, r.Contract)
			} else {
				included = append(included, r)
			}
		}
	}

	// Extract metric vectors from included rows
	metrics := map[string][]float64{
		"EvmLisaBlocks":     {},
		"EvmLisaEdges":      {},
		"EvmFlowBlocks":     {},
		"EvmFlowEdges":      {},
		"EvmLisaDeadBlocks": {},
		"EvmFlowPrecision":       {},
		"EvmFlowRecall":          {},
		"EvmFlowF1":              {},
		"Jaccard":                {},
		"EdgeInflationRatio":     {},
		"EvmFlowMatched":         {},
		"EvmFlowSpurious":        {},
		"EvmFlowMissing":         {},
	}

	for _, r := range included {
		metrics["EvmLisaBlocks"] = append(metrics["EvmLisaBlocks"], float64(r.Metrics.Tool1Blocks))
		metrics["EvmLisaEdges"] = append(metrics["EvmLisaEdges"], float64(r.Metrics.Tool1Edges))
		metrics["EvmFlowBlocks"] = append(metrics["EvmFlowBlocks"], float64(r.Metrics.Tool2Blocks))
		metrics["EvmFlowEdges"] = append(metrics["EvmFlowEdges"], float64(r.Metrics.Tool2Edges))
		metrics["EvmLisaDeadBlocks"] = append(metrics["EvmLisaDeadBlocks"], float64(r.Metrics.Tool1DeadBlocks))
		metrics["EvmFlowPrecision"] = append(metrics["EvmFlowPrecision"], r.Metrics.Precision)
		metrics["EvmFlowRecall"] = append(metrics["EvmFlowRecall"], r.Metrics.Recall)
		metrics["EvmFlowF1"] = append(metrics["EvmFlowF1"], r.Metrics.F1)
		metrics["Jaccard"] = append(metrics["Jaccard"], r.Metrics.Jaccard)
		// EdgeInflationRatio = EvmFlowEdges / EvmLisaEdges. Skip if both tools have 0 edges.
		if r.Metrics.Tool1Edges > 0 || r.Metrics.Tool2Edges > 0 {
			inflation := 0.0
			if r.Metrics.Tool1Edges > 0 {
				inflation = float64(r.Metrics.Tool2Edges) / float64(r.Metrics.Tool1Edges)
			}
			metrics["EdgeInflationRatio"] = append(metrics["EdgeInflationRatio"], inflation)
		}
		metrics["EvmFlowMatched"] = append(metrics["EvmFlowMatched"], float64(r.Metrics.MatchedEdges))
		metrics["EvmFlowSpurious"] = append(metrics["EvmFlowSpurious"], float64(r.Metrics.SpuriousEdges))
		metrics["EvmFlowMissing"] = append(metrics["EvmFlowMissing"], float64(r.Metrics.MissingEdges))
	}

	result := make(map[string]SummaryStats)
	for name, values := range metrics {
		result[name] = computeStats(values)
	}

	return BaselineSummary{
		Baseline: baseline,
		Metrics:  result,
		Count:    len(included),
		Excluded: excluded,
	}
}

// ContractMetricsRow pairs a contract ID with its runtime EdgeMetrics.
type ContractMetricsRow struct {
	Contract string
	Metrics  EdgeMetrics
}

// MADResult holds the intermediate values from MAD outlier detection.
type MADResult struct {
	MedianF1  float64
	MAD       float64
	Threshold float64
}

// ComputeMAD computes MAD (Median Absolute Deviation) stats on F1 score.
// Returns the MAD result and a boolean slice marking outliers.
// A contract is an outlier if F1 falls below median - 3.5 * MAD (low tail only).
func ComputeMAD(rows []ContractMetricsRow) (MADResult, []bool) {
	if len(rows) < 4 {
		return MADResult{}, make([]bool, len(rows))
	}

	f1s := make([]float64, len(rows))
	for i, r := range rows {
		f1s[i] = r.Metrics.F1
	}

	f1sSorted := make([]float64, len(f1s))
	copy(f1sSorted, f1s)
	sort.Float64s(f1sSorted)
	medianF1 := medianValue(f1sSorted)

	absDeviations := make([]float64, len(rows))
	for i, f1 := range f1s {
		absDeviations[i] = math.Abs(f1 - medianF1)
	}

	devsSorted := make([]float64, len(absDeviations))
	copy(devsSorted, absDeviations)
	sort.Float64s(devsSorted)
	mad := medianValue(devsSorted)

	result := MADResult{MedianF1: medianF1, MAD: mad, Threshold: 3.5 * mad}

	if mad == 0 {
		return result, make([]bool, len(rows))
	}

	// Only flag low F1 outliers — contracts that perform significantly worse than median.
	// High-F1 contracts (near-perfect tool agreement) are not outliers.
	lowThreshold := medianF1 - result.Threshold
	outliers := make([]bool, len(rows))
	for i, f1 := range f1s {
		if f1 < lowThreshold {
			outliers[i] = true
		}
	}
	return result, outliers
}

// DetectOutliersMAD returns a boolean slice marking outliers.
// Uses MAD (Median Absolute Deviation) on F1 score.
// A contract is an outlier if |F1 - median| > 3.5 * MAD.
func DetectOutliersMAD(rows []ContractMetricsRow) []bool {
	_, outliers := ComputeMAD(rows)
	return outliers
}

// computeStats computes mean, median, stddev, min, max for a float64 slice.
func computeStats(values []float64) SummaryStats {
	if len(values) == 0 {
		return SummaryStats{}
	}

	sorted := make([]float64, len(values))
	copy(sorted, values)
	sort.Float64s(sorted)

	mean := meanValue(values)
	stddev := stddevValue(values, mean)

	return SummaryStats{
		Mean:   mean,
		Median: medianValue(sorted),
		StdDev: stddev,
		Min:    sorted[0],
		Max:    sorted[len(sorted)-1],
	}
}

func meanValue(v []float64) float64 {
	if len(v) == 0 {
		return 0
	}
	sum := 0.0
	for _, x := range v {
		sum += x
	}
	return sum / float64(len(v))
}

func medianValue(sorted []float64) float64 {
	n := len(sorted)
	if n == 0 {
		return 0
	}
	if n%2 == 1 {
		return sorted[n/2]
	}
	return (sorted[n/2-1] + sorted[n/2]) / 2.0
}

func stddevValue(v []float64, mean float64) float64 {
	if len(v) < 2 {
		return 0
	}
	sumSq := 0.0
	for _, x := range v {
		d := x - mean
		sumSq += d * d
	}
	return math.Sqrt(sumSq / float64(len(v)-1)) // sample stddev
}
