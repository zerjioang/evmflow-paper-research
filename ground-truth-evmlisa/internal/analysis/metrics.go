package analysis

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"time"
)

// AggregateMetrics holds running aggregate statistics across all analyzed contracts.
// Sum fields are persisted to disk for incremental mean computation.
type AggregateMetrics struct {
	TotalContracts       int     `json:"total_contracts"`
	TotalFunctions       int     `json:"total_functions"`
	TotalSourceEdges     int     `json:"total_source_edges"`
	TotalBytecodeEdges   int     `json:"total_bytecode_edges"`
	TotalMatched         int     `json:"total_matched"`
	TotalMissing         int     `json:"total_missing"`
	TotalSpurious        int     `json:"total_spurious"`
	TotalUnresolved      int     `json:"total_unresolved"`
	MeanPrecision        float64 `json:"mean_precision"`
	MeanRecall           float64 `json:"mean_recall"`
	MeanF1Score          float64 `json:"mean_f1_score"`
	MeanJaccard          float64 `json:"mean_jaccard"`
	MeanEdgeExcessRatio  float64 `json:"mean_edge_excess_ratio"`
	MeanEdgeDeficitRatio float64 `json:"mean_edge_deficit_ratio"`
	LastUpdated          string  `json:"last_updated"`
	SumPrecision         float64 `json:"_sum_precision"`
	SumRecall            float64 `json:"_sum_recall"`
	SumF1                float64 `json:"_sum_f1"`
	SumJaccard           float64 `json:"_sum_jaccard"`
	SumEER               float64 `json:"_sum_eer"`
	SumEDR               float64 `json:"_sum_edr"`
}

func aggregateMetricsPath(dataDir string) string {
	return filepath.Join(dataDir, "state", "aggregate_metrics.json")
}

// LoadAggregateMetrics loads aggregate metrics from disk. Returns empty struct if not found.
func LoadAggregateMetrics(dataDir string) (*AggregateMetrics, error) {
	path := aggregateMetricsPath(dataDir)
	data, err := os.ReadFile(path)
	if err != nil {
		if os.IsNotExist(err) {
			return &AggregateMetrics{}, nil
		}
		return nil, fmt.Errorf("read aggregate_metrics.json: %w", err)
	}
	var agg AggregateMetrics
	if err := json.Unmarshal(data, &agg); err != nil {
		return nil, fmt.Errorf("unmarshal aggregate_metrics.json: %w", err)
	}
	return &agg, nil
}

// UpdateAggregateMetrics adds a ContractMetrics entry to the running aggregate and saves to disk.
func UpdateAggregateMetrics(dataDir string, cm *ContractMetrics) error {
	agg, err := LoadAggregateMetrics(dataDir)
	if err != nil {
		return err
	}

	agg.TotalContracts++
	agg.TotalFunctions += cm.TotalFunctions
	agg.TotalSourceEdges += cm.TotalSourceEdges
	agg.TotalBytecodeEdges += cm.TotalBytecodeEdges
	agg.TotalMatched += cm.Matched
	agg.TotalMissing += cm.Missing
	agg.TotalSpurious += cm.Spurious
	agg.TotalUnresolved += cm.UnresolvedJumps

	agg.SumPrecision += cm.Precision
	agg.SumRecall += cm.Recall
	agg.SumF1 += cm.F1Score
	agg.SumJaccard += cm.Jaccard
	agg.SumEER += cm.EdgeExcessRatio
	agg.SumEDR += cm.EdgeDeficitRatio

	n := float64(agg.TotalContracts)
	agg.MeanPrecision = agg.SumPrecision / n
	agg.MeanRecall = agg.SumRecall / n
	agg.MeanF1Score = agg.SumF1 / n
	agg.MeanJaccard = agg.SumJaccard / n
	agg.MeanEdgeExcessRatio = agg.SumEER / n
	agg.MeanEdgeDeficitRatio = agg.SumEDR / n
	agg.LastUpdated = time.Now().UTC().Format(time.RFC3339)

	return saveAggregateMetrics(dataDir, agg)
}

func saveAggregateMetrics(dataDir string, agg *AggregateMetrics) error {
	path := aggregateMetricsPath(dataDir)
	if err := os.MkdirAll(filepath.Dir(path), 0755); err != nil {
		return err
	}
	data, err := json.MarshalIndent(agg, "", "  ")
	if err != nil {
		return err
	}
	return os.WriteFile(path, data, 0644)
}
