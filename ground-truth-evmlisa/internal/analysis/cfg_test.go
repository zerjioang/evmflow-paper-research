package analysis

import (
	"testing"
)

func TestComputeMetrics(t *testing.T) {
	const eps = 1e-9
	p, r, f1, j, eer, edr := ComputeMetrics(8, 2, 2, 10, 10)
	if p != 0.8 {
		t.Errorf("precision: got %f want 0.8", p)
	}
	if r != 0.8 {
		t.Errorf("recall: got %f want 0.8", r)
	}
	if f1 < 0.8-eps || f1 > 0.8+eps {
		t.Errorf("f1: got %f want 0.8", f1)
	}
	if j != 0.8/1.2 {
		t.Errorf("jaccard: got %f want %f", j, 0.8/1.2)
	}
	_ = eer
	_ = edr
}

func TestComputeMetricsDivZero(t *testing.T) {
	p, r, f1, j, eer, edr := ComputeMetrics(0, 0, 0, 0, 0)
	if p != 0 || r != 0 || f1 != 0 || j != 0 || eer != 0 || edr != 0 {
		t.Error("expected all zeros for zero inputs")
	}
}
