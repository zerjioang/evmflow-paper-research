package chains

import (
	"fmt"
	"sort"
)

// ChainConfig holds API and metadata for an Etherscan-compatible chain.
type ChainConfig struct {
	Name        string
	ChainID     int
	APIURL      string
	ExplorerURL string
}

// BuiltinChains maps chain slugs to their configuration.
// Using Etherscan API V2 endpoints (https://docs.etherscan.io/v2-migration)
var BuiltinChains = map[string]ChainConfig{
	"ethereum": {
		Name:        "ethereum",
		ChainID:     1,
		APIURL:      "https://api.etherscan.io/v2/api",
		ExplorerURL: "https://etherscan.io",
	},
	"polygon": {
		Name:        "polygon",
		ChainID:     137,
		APIURL:      "https://api.polygonscan.com/api",
		ExplorerURL: "https://polygonscan.com",
	},
	"bsc": {
		Name:        "bsc",
		ChainID:     56,
		APIURL:      "https://api.bscscan.com/api",
		ExplorerURL: "https://bscscan.com",
	},
	"arbitrum": {
		Name:        "arbitrum",
		ChainID:     42161,
		APIURL:      "https://api.arbiscan.io/api",
		ExplorerURL: "https://arbiscan.io",
	},
	"optimism": {
		Name:        "optimism",
		ChainID:     10,
		APIURL:      "https://api-optimistic.etherscan.io/api",
		ExplorerURL: "https://optimistic.etherscan.io",
	},
	"base": {
		Name:        "base",
		ChainID:     8453,
		APIURL:      "https://api.basescan.org/api",
		ExplorerURL: "https://basescan.org",
	},
	"avalanche": {
		Name:        "avalanche",
		ChainID:     43114,
		APIURL:      "https://api.snowtrace.io/api",
		ExplorerURL: "https://snowtrace.io",
	},
}

// Get returns the chain config for the given slug, or an error if unknown.
func Get(slug string) (ChainConfig, error) {
	cfg, ok := BuiltinChains[slug]
	if !ok {
		return ChainConfig{}, fmt.Errorf("unknown chain: %s (available: %v)", slug, knownSlugs())
	}
	return cfg, nil
}

// knownSlugs returns all registered chain slugs.
func knownSlugs() []string {
	slugs := make([]string, 0, len(BuiltinChains))
	for k := range BuiltinChains {
		slugs = append(slugs, k)
	}
	sort.Strings(slugs)
	return slugs
}
