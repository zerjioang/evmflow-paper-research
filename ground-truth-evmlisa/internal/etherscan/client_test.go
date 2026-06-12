package etherscan

import (
	"context"
	"encoding/json"
	"net/http"
	"net/http/httptest"
	"testing"
)

func TestGetSourceCode(t *testing.T) {
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		resp := SourceCodeResponse{
			Status:  "1",
			Message: "OK",
			Result: []ContractInfo{
				{ContractName: "TestToken", CompilerVersion: "v0.8.20"},
			},
		}
		_ = json.NewEncoder(w).Encode(resp)
	}))
	defer srv.Close()

	limiter := NewLimiter(100, 100_000)
	client := NewClient(srv.URL, 1, "dummy-key", limiter)

	resp, err := client.GetSourceCode(context.Background(), "0xdeadbeef")
	if err != nil {
		t.Fatalf("unexpected error: %v", err)
	}
	if len(resp.Result) == 0 {
		t.Fatal("expected at least one result")
	}
	if resp.Result[0].ContractName != "TestToken" {
		t.Errorf("got %q want TestToken", resp.Result[0].ContractName)
	}
}

