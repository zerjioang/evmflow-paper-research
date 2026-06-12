package etherscan

import "encoding/json"

// ContractInfo holds the verified source code response from Etherscan.
type ContractInfo struct {
	SourceCode           string `json:"SourceCode"`
	ABI                  string `json:"ABI"`
	ContractName         string `json:"ContractName"`
	CompilerVersion      string `json:"CompilerVersion"`
	OptimizationUsed     string `json:"OptimizationUsed"`
	Runs                 string `json:"Runs"`
	ConstructorArguments string `json:"ConstructorArguments"`
	EVMVersion           string `json:"EVMVersion"`
	Library              string `json:"Library"`
	LicenseType          string `json:"LicenseType"`
	Proxy                string `json:"Proxy"`
	Implementation       string `json:"Implementation"`
	SwarmSource          string `json:"SwarmSource"`
}

// SourceCodeResponse wraps the Etherscan API response for source code.
type SourceCodeResponse struct {
	Status  string         `json:"status"`
	Message string         `json:"message"`
	Result  []ContractInfo `json:"result"`
}

// UnmarshalJSON handles cases where the API returns result as a string (error) or array.
func (s *SourceCodeResponse) UnmarshalJSON(data []byte) error {
	type alias struct {
		Status  string          `json:"status"`
		Message string          `json:"message"`
		Result  json.RawMessage `json:"result"`
	}
	var aux alias
	if err := json.Unmarshal(data, &aux); err != nil {
		return err
	}
	s.Status = aux.Status
	s.Message = aux.Message

	// Try to unmarshal as array first
	var items []ContractInfo
	if err := json.Unmarshal(aux.Result, &items); err == nil {
		s.Result = items
		return nil
	}

	// If it's a string (including empty string or error), treat as single-element array
	var str string
	if err := json.Unmarshal(aux.Result, &str); err == nil {
		if str != "" {
			s.Result = []ContractInfo{{SourceCode: str}}
		} else {
			s.Result = []ContractInfo{}
		}
		return nil
	}

	return nil
}

// ABIResponse wraps the Etherscan API response for ABI.
type ABIResponse struct {
	Status  string `json:"status"`
	Message string `json:"message"`
	Result  string `json:"result"`
}

// ContractListResponse wraps the Etherscan API response for contract list.
type ContractListResponse struct {
	Status  string             `json:"status"`
	Message string             `json:"message"`
	Result  []ContractListItem `json:"result"`
}

// ContractListItem is a single entry in the verified contract list.
type ContractListItem struct {
	Address         string `json:"contractaddress"`
	ContractName    string `json:"contractname"`
	CompilerVersion string `json:"compilerversion"`
	TxHash          string `json:"txhash"`
	Verified        string `json:"verified"`
}

// EthCallResponse wraps Etherscan JSON-RPC proxy responses.
type EthCallResponse struct {
	JSONRPC string `json:"jsonrpc"`
	ID      int    `json:"id"`
	Result  string `json:"result"`
}

// UnmarshalJSON handles cases where the API returns result as a string (empty) or array.
func (c *ContractListResponse) UnmarshalJSON(data []byte) error {
	type alias struct {
		Status  string          `json:"status"`
		Message string          `json:"message"`
		Result  json.RawMessage `json:"result"`
	}
	var aux alias
	if err := json.Unmarshal(data, &aux); err != nil {
		return err
	}
	c.Status = aux.Status
	c.Message = aux.Message

	// Try to unmarshal as array first
	var items []ContractListItem
	if err := json.Unmarshal(aux.Result, &items); err == nil {
		c.Result = items
		return nil
	}

	// If it's a string (including empty string), treat as empty result
	var s string
	if err := json.Unmarshal(aux.Result, &s); err == nil {
		c.Result = []ContractListItem{}
		return nil
	}

	return nil
}

