package etherscan

import (
	"encoding/csv"
	"fmt"
	"os"
	"strings"

	"golang.org/x/net/html"
)

// ScrapedContract is a contract extracted from the verified contracts page.
type ScrapedContract struct {
	Address         string
	Name            string
	CompilerVersion string
	VerifiedAt      string
	License         string
}

// ParseVerifiedContractsHTML parses the Etherscan verified contracts HTML file.
// Expected columns: Address | Contract Name | Compiler | Version | Balance | Txns | Setting | Verified | Audit | License | Similar Contract
func ParseVerifiedContractsHTML(filePath string) ([]ScrapedContract, error) {
	data, err := os.ReadFile(filePath)
	if err != nil {
		return nil, fmt.Errorf("read %s: %w", filePath, err)
	}

	doc, err := html.Parse(strings.NewReader(string(data)))
	if err != nil {
		return nil, fmt.Errorf("parse HTML: %w", err)
	}

	return parseVerifiedContractsTable(doc), nil
}

func parseVerifiedContractsTable(n *html.Node) []ScrapedContract {
	var contracts []ScrapedContract

	var walkTable func(*html.Node)
	walkTable = func(node *html.Node) {
		if node.Type == html.ElementNode && node.Data == "table" {
			contracts = append(contracts, parseTable(node)...)
		}
		for c := node.FirstChild; c != nil; c = c.NextSibling {
			walkTable(c)
		}
	}

	walkTable(n)
	return contracts
}

func parseTable(tableNode *html.Node) []ScrapedContract {
	var contracts []ScrapedContract

	// Find tbody
	var tbody *html.Node
	for c := tableNode.FirstChild; c != nil; c = c.NextSibling {
		if c.Type == html.ElementNode && c.Data == "tbody" {
			tbody = c
			break
		}
	}

	if tbody == nil {
		return contracts
	}

	// Parse each row
	for row := tbody.FirstChild; row != nil; row = row.NextSibling {
		if row.Type == html.ElementNode && row.Data == "tr" {
			if contract := parseTableRow(row); contract != nil {
				contracts = append(contracts, *contract)
			}
		}
	}

	return contracts
}

func parseTableRow(tr *html.Node) *ScrapedContract {
	var cells []*html.Node
	for c := tr.FirstChild; c != nil; c = c.NextSibling {
		if c.Type == html.ElementNode && c.Data == "td" {
			cells = append(cells, c)
		}
	}

	// Columns: Address(0) | Name(1) | Compiler(2) | Version(3) | Balance(4) | Txns(5) | Setting(6) | Verified(7) | Audit(8) | License(9) | Similar(10)
	if len(cells) < 10 {
		return nil
	}

	// Extract address from first cell (contains link with full address)
	address := extractAddressFromCell(cells[0])
	if address == "" {
		return nil
	}

	name := strings.TrimSpace(extractText(cells[1]))
	compiler := strings.TrimSpace(extractText(cells[2]))
	version := strings.TrimSpace(extractText(cells[3]))
	verified := strings.TrimSpace(extractText(cells[7]))
	license := strings.TrimSpace(extractText(cells[9]))

	compilerVersion := compiler
	if version != "" && !strings.Contains(compiler, version) {
		compilerVersion = compiler + " " + version
	}

	return &ScrapedContract{
		Address:         strings.ToLower(address),
		Name:            name,
		CompilerVersion: compilerVersion,
		VerifiedAt:      verified,
		License:         license,
	}
}

func extractAddressFromCell(cell *html.Node) string {
	// Look for data-clipboard-text attribute which contains full address
	var findAddress func(*html.Node) string
	findAddress = func(node *html.Node) string {
		if node.Type == html.ElementNode && node.Data == "a" {
			for _, attr := range node.Attr {
				if attr.Key == "data-clipboard-text" && strings.HasPrefix(attr.Val, "0x") && len(attr.Val) >= 42 {
					return attr.Val[:42]
				}
			}
		}
		for c := node.FirstChild; c != nil; c = c.NextSibling {
			if addr := findAddress(c); addr != "" {
				return addr
			}
		}
		return ""
	}
	return findAddress(cell)
}

func extractText(n *html.Node) string {
	var text string
	var walk func(*html.Node)
	walk = func(node *html.Node) {
		if node.Type == html.TextNode {
			text += node.Data
		}
		for c := node.FirstChild; c != nil; c = c.NextSibling {
			walk(c)
		}
	}
	walk(n)
	return strings.TrimSpace(text)
}

// SaveContractsAsCSV writes contracts to a CSV file.
func SaveContractsAsCSV(filePath string, contracts []ScrapedContract) error {
	f, err := os.Create(filePath)
	if err != nil {
		return fmt.Errorf("create %s: %w", filePath, err)
	}
	defer f.Close()

	w := csv.NewWriter(f)
	defer w.Flush()

	// Write header
	if err := w.Write([]string{"Address", "Name", "Compiler", "Verified", "License"}); err != nil {
		return err
	}

	// Write rows
	for _, c := range contracts {
		if err := w.Write([]string{c.Address, c.Name, c.CompilerVersion, c.VerifiedAt, c.License}); err != nil {
			return err
		}
	}

	return w.Error()
}

// LoadContractsFromCSV reads contracts from a CSV file.
func LoadContractsFromCSV(filePath string) ([]ScrapedContract, error) {
	f, err := os.Open(filePath)
	if err != nil {
		return nil, fmt.Errorf("open %s: %w", filePath, err)
	}
	defer f.Close()

	r := csv.NewReader(f)
	records, err := r.ReadAll()
	if err != nil {
		return nil, fmt.Errorf("read %s: %w", filePath, err)
	}

	if len(records) < 2 {
		return nil, fmt.Errorf("CSV must have header + at least one row")
	}

	var contracts []ScrapedContract
	for _, row := range records[1:] {
		if len(row) < 5 {
			continue
		}
		contracts = append(contracts, ScrapedContract{
			Address:         strings.ToLower(strings.TrimSpace(row[0])),
			Name:            strings.TrimSpace(row[1]),
			CompilerVersion: strings.TrimSpace(row[2]),
			VerifiedAt:      strings.TrimSpace(row[3]),
			License:         strings.TrimSpace(row[4]),
		})
	}

	return contracts, nil
}
