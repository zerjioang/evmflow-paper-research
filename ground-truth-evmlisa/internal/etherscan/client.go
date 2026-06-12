package etherscan

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"net/http"
	"net/url"
	"time"
)

// ErrNotFound is returned when Etherscan returns 404.
var ErrNotFound = fmt.Errorf("contract not found")

// Client wraps the Etherscan API HTTP client.
type Client struct {
	baseURL string
	chainID int
	apiKey  string
	http    *http.Client
	limiter *Limiter
}

// NewClient creates a new Etherscan API client.
func NewClient(baseURL string, chainID int, apiKey string, limiter *Limiter) *Client {
	return &Client{
		baseURL: baseURL,
		chainID: chainID,
		apiKey:  apiKey,
		http:    &http.Client{Timeout: 30 * time.Second},
		limiter: limiter,
	}
}

// do executes a GET request with rate limiting and retries.
func (c *Client) do(ctx context.Context, params url.Values, target interface{}) error {
	params.Set("apikey", c.apiKey)
	// V2 API requires chainid parameter
	if c.chainID > 0 {
		params.Set("chainid", fmt.Sprintf("%d", c.chainID))
	}
	reqURL := fmt.Sprintf("%s?%s", c.baseURL, params.Encode())

	var lastErr error
	for attempt := 0; attempt < 3; attempt++ {
		if err := c.limiter.Wait(ctx); err != nil {
			return err
		}

		req, err := http.NewRequestWithContext(ctx, "GET", reqURL, nil)
		if err != nil {
			return fmt.Errorf("creating request: %w", err)
		}

		req.Header.Set("User-Agent", "etherscan-go/1.0")

		resp, err := c.http.Do(req)
		if err != nil {
			lastErr = fmt.Errorf("http request: %w", err)
			time.Sleep(backoff(attempt))
			continue
		}

		body, err := io.ReadAll(resp.Body)
		resp.Body.Close()
		if err != nil {
			lastErr = fmt.Errorf("reading body: %w", err)
			time.Sleep(backoff(attempt))
			continue
		}

		if resp.StatusCode == 429 {
			lastErr = fmt.Errorf("rate limited (429)")
			time.Sleep(backoff(attempt) * 2)
			continue
		}

		if resp.StatusCode == 404 {
			return fmt.Errorf("not found (404): %w", ErrNotFound)
		}

		if resp.StatusCode != 200 {
			lastErr = fmt.Errorf("unexpected status %d: %s", resp.StatusCode, string(body))
			time.Sleep(backoff(attempt))
			continue
		}

		if err := json.Unmarshal(body, target); err != nil {
			return fmt.Errorf("unmarshal response: %w", err)
		}

		return nil
	}

	return fmt.Errorf("max retries exceeded: %w", lastErr)
}

func backoff(attempt int) time.Duration {
	durations := []time.Duration{1 * time.Second, 2 * time.Second, 4 * time.Second}
	if attempt >= len(durations) {
		return 8 * time.Second
	}
	return durations[attempt]
}

// GetSourceCode fetches verified source code for a contract address.
func (c *Client) GetSourceCode(ctx context.Context, address string) (*SourceCodeResponse, error) {
	params := url.Values{}
	params.Set("module", "contract")
	params.Set("action", "getsourcecode")
	params.Set("address", address)

	var resp SourceCodeResponse
	if err := c.do(ctx, params, &resp); err != nil {
		return nil, err
	}
	if resp.Status != "1" {
		msg := resp.Message
		if msg == "" {
			msg = "unknown error"
		}
		return nil, fmt.Errorf("getsourcecode failed (status=%s): %s", resp.Status, msg)
	}
	return &resp, nil
}

// GetABI fetches the ABI for a contract address.
func (c *Client) GetABI(ctx context.Context, address string) (*ABIResponse, error) {
	params := url.Values{}
	params.Set("module", "contract")
	params.Set("action", "getabi")
	params.Set("address", address)

	var resp ABIResponse
	if err := c.do(ctx, params, &resp); err != nil {
		return nil, err
	}
	if resp.Status != "1" {
		return nil, fmt.Errorf("etherscan API error: %s", resp.Message)
	}
	return &resp, nil
}

// GetContractList fetches the verified contract address list (paginated).
func (c *Client) GetContractList(ctx context.Context, page, offset int) (*ContractListResponse, error) {
	params := url.Values{}
	params.Set("module", "contract")
	params.Set("action", "listcontracts")
	params.Set("page", fmt.Sprintf("%d", page))
	params.Set("offset", fmt.Sprintf("%d", offset))
	params.Set("sort", "asc")

	var resp ContractListResponse
	if err := c.do(ctx, params, &resp); err != nil {
		return nil, err
	}
	if resp.Status != "1" {
		return nil, fmt.Errorf("etherscan API error: %s", resp.Message)
	}
	return &resp, nil
}

// GetDeployedBytecode fetches the deployed bytecode for a contract address via eth_getCode proxy.
func (c *Client) GetDeployedBytecode(ctx context.Context, address string) (string, error) {
	params := url.Values{}
	params.Set("module", "proxy")
	params.Set("action", "eth_getCode")
	params.Set("address", address)
	params.Set("tag", "latest")

	var resp EthCallResponse
	if err := c.do(ctx, params, &resp); err != nil {
		return "", err
	}
	// Result is "0x" if no code, or "0x..." hex string
	if resp.Result == "" || resp.Result == "0x" {
		return "", nil
	}
	return resp.Result, nil
}
