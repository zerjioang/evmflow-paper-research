package compiler

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
)

var versionRe = regexp.MustCompile(`(\d+\.\d+\.\d+)`)

// NormalizeVersion strips leading "v" and commit suffixes from a compiler version string.
// e.g. "v0.8.24+commit.e11b9ed9" -> "0.8.24"
func NormalizeVersion(raw string) (string, error) {
	m := versionRe.FindString(raw)
	if m == "" {
		return "", fmt.Errorf("cannot parse solc version: %q", raw)
	}
	return m, nil
}

// SolcPath returns the path to the solc binary for the given normalized version.
// Follows the solc-select convention: ~/.solcx/<version>/solc
func SolcPath(version string) string {
	home, _ := os.UserHomeDir()
	return filepath.Join(home, ".solcx", version, "solc")
}

// EnsureSolc verifies that a solc binary exists for the given normalized version.
// It checks ~/.solcx/<version>/solc first, then PATH, then solc-select artifacts.
// If the exact version is not found, it tries to install it via solc-select.
// As last resort, returns the best available solc version (may require pragma relaxation).
func EnsureSolc(version string) (string, error) {
	native := SolcPath(version)
	if _, err := os.Stat(native); err == nil && supportsStandardJSON(native) {
		return native, nil
	}

	// Try PATH fallback: check if `solc` is the requested version AND supports --standard-json
	solcBin, err := exec.LookPath("solc")
	if err == nil {
		out, err := exec.Command(solcBin, "--version").Output()
		if err == nil {
			pathVersion, err := NormalizeVersion(string(out))
			if err == nil && pathVersion == version && supportsStandardJSON(solcBin) {
				return solcBin, nil
			}
		}
	}

	// Try finding an available version in solc-select artifacts
	available := findAvailableSolcVersions()
	if len(available) > 0 {
		bestVersion := findBestSolcVersion(version, available)
		for bestVersion != "" {
			candidate := getSolcSelectBinary(bestVersion)
			if _, err := os.Stat(candidate); err == nil && supportsStandardJSON(candidate) {
				return candidate, nil
			}
			available = removeVersion(available, bestVersion)
			bestVersion = findBestSolcVersion(version, available)
		}
	}

	// Try installing the exact version via solc-select
	if err := InstallSolc(version); err == nil {
		if _, err := os.Stat(native); err == nil && supportsStandardJSON(native) {
			return native, nil
		}
		// Re-check artifacts after install
		available = findAvailableSolcVersions()
		bestVersion := findBestSolcVersion(version, available)
		if bestVersion != "" {
			candidate := getSolcSelectBinary(bestVersion)
			if _, err := os.Stat(candidate); err == nil && supportsStandardJSON(candidate) {
				return candidate, nil
			}
		}
	}

	if len(available) > 0 {
		return "", fmt.Errorf("solc %s not found; available versions from solc-select: %v", version, available)
	}

	return "", fmt.Errorf("solc %s not found at %s, not in PATH, and not in solc-select artifacts", version, native)
}

// supportsStandardJSON checks whether a solc binary supports --standard-json.
// --standard-json was introduced in solc 0.3.6.
// Uses version detection instead of --help parsing for reliability across solc versions.
func supportsStandardJSON(solcBin string) bool {
	v, err := VersionFromBinary(solcBin)
	if err != nil {
		// Fallback to --help check if version detection fails
		out, err2 := exec.Command(solcBin, "--help").CombinedOutput()
		if err2 != nil {
			return false
		}
		return strings.Contains(string(out), "standard-json")
	}
	return versionAtLeast(v, "0.3.6")
}

// versionAtLeast returns true if version v is >= min.
func versionAtLeast(v, min string) bool {
	vp := strings.Split(v, ".")
	mp := strings.Split(min, ".")
	for i := 0; i < 3 && i < len(vp) && i < len(mp); i++ {
		var vn, mn int
		fmt.Sscanf(vp[i], "%d", &vn)
		fmt.Sscanf(mp[i], "%d", &mn)
		if vn > mn {
			return true
		}
		if vn < mn {
			return false
		}
	}
	return true // versions equal up to 3 components
}

// removeVersion removes a version from a sorted slice.
func removeVersion(versions []string, target string) []string {
	for i, v := range versions {
		if v == target {
			return append(versions[:i], versions[i+1:]...)
		}
	}
	return versions
}

// VersionFromBinary returns the normalized version string for the solc at the given path.
func VersionFromBinary(solcBin string) (string, error) {
	out, err := exec.Command(solcBin, "--version").Output()
	if err != nil {
		return "", fmt.Errorf("solc --version: %w", err)
	}
	v, err := NormalizeVersion(string(out))
	if err != nil {
		return "", fmt.Errorf("parse version from %s: %w", solcBin, err)
	}
	return v, nil
}

// InstallSolc installs a specific solc version via solc-select.
func InstallSolc(version string) error {
	native := SolcPath(version)
	if _, err := os.Stat(native); err == nil {
		return nil // already installed
	}

	solcSelect, err := exec.LookPath("solc-select")
	if err != nil {
		return fmt.Errorf("solc-select not in PATH; cannot install solc %s automatically", version)
	}

	cmd := exec.Command(solcSelect, "install", version)
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		return fmt.Errorf("solc-select install %s: %w", version, err)
	}

	// After install, binary should be at ~/.solcx/<version>/solc
	if _, err := os.Stat(native); err != nil {
		// Fallback: check ~/.solcx/solc-v<version>
		alt := filepath.Join(filepath.Dir(filepath.Dir(native)), fmt.Sprintf("solc-v%s", version))
		if _, err2 := os.Stat(alt); err2 == nil {
			// Create expected directory structure
			dir := filepath.Dir(native)
			if err3 := os.MkdirAll(dir, 0755); err3 != nil {
				return err3
			}
			return os.Symlink(alt, native)
		}
		return fmt.Errorf("solc-select install completed but binary not found at %s", native)
	}

	return nil
}

// findAvailableSolcVersions lists all solc versions available in solc-select artifacts.
func findAvailableSolcVersions() []string {
	home, err := os.UserHomeDir()
	if err != nil {
		return nil
	}

	artifactsDir := filepath.Join(home, ".solc-select", "artifacts")
	entries, err := os.ReadDir(artifactsDir)
	if err != nil {
		return nil
	}

	var versions []string
	for _, entry := range entries {
		if !entry.IsDir() {
			continue
		}
		name := entry.Name()
		if strings.HasPrefix(name, "solc-") {
			// Extract version from "solc-0.8.20"
			version := strings.TrimPrefix(name, "solc-")
			versions = append(versions, version)
		}
	}

	sort.Strings(versions)
	return versions
}

// findBestSolcVersion finds the best matching solc version from available versions.
// Prioritizes: exact match > same major.minor > latest available.
func findBestSolcVersion(needed string, available []string) string {
	// 1. Exact match
	for _, v := range available {
		if v == needed {
			return v
		}
	}

	// 2. Same major.minor (e.g., 0.4.26 for needed 0.4.24)
	neededParts := strings.Split(needed, ".")
	if len(neededParts) >= 2 {
		prefix := neededParts[0] + "." + neededParts[1]
		for _, v := range available {
			if strings.HasPrefix(v, prefix+".") {
				return v
			}
		}
		// Try just major.minor prefix matching (e.g., 0.4.x)
		for _, v := range available {
			parts := strings.Split(v, ".")
			if len(parts) >= 2 && parts[0] == neededParts[0] && parts[1] == neededParts[1] {
				return v
			}
		}
	}

	// 3. Latest available (best-effort fallback — may require pragma relaxation)
	if len(available) > 0 {
		return available[len(available)-1]
	}

	return ""
}

// getSolcSelectBinary returns the path to a solc binary in solc-select artifacts.
// Binary is named solc-<version>, e.g., ~/.solc-select/artifacts/solc-0.8.34/solc-0.8.34
func getSolcSelectBinary(version string) string {
	home, _ := os.UserHomeDir()
	binName := fmt.Sprintf("solc-%s", version)
	return filepath.Join(home, ".solc-select", "artifacts", binName, binName)
}

// SupportedEVMVersionForSolc maps a normalized solc version to its default EVM version string.
func SupportedEVMVersionForSolc(solcVersion string) string {
	// For versions >= 0.8.20 default to paris; >= 0.8.24 use cancun
	parts := strings.Split(solcVersion, ".")
	if len(parts) != 3 {
		return "london"
	}
	minor := parts[1]
	patch := parts[2]
	switch {
	case minor >= "8" && patch >= "24":
		return "cancun"
	case minor >= "8" && patch >= "20":
		return "paris"
	default:
		return "london"
	}
}
