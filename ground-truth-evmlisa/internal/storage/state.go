package storage

import (
	"database/sql"
	"fmt"
	"time"

	_ "github.com/mattn/go-sqlite3"
)

// ContractState tracks the processing stage of a contract.
type ContractState struct {
	Chain           string `json:"chain"`
	Address         string `json:"address"`
	ContractName    string `json:"contract_name"`
	CompilerVersion string `json:"compiler_version"`
	Optimization    int    `json:"optimization"`
	Runs            int    `json:"runs"`
	EVMVersion      string `json:"evm_version"`
	LicenseType     string `json:"license_type"`
	Proxy           int    `json:"proxy"`
	Implementation  string `json:"implementation"`
	Downloaded      int    `json:"downloaded"`
	Compiled        int    `json:"compiled"`
	SlitherDone     int    `json:"slither_done"`
	BytecodeDone    int    `json:"bytecode_done"`
	Analyzed        int    `json:"analyzed"`
	BytecodeHash    string `json:"bytecode_hash"`
	CreatedAt       string `json:"created_at"`
	UpdatedAt       string `json:"updated_at"`
}

// StateDB wraps the SQLite database for state tracking.
type StateDB struct {
	db *sql.DB
}

// OpenState opens (or creates) the SQLite database at the given path.
func OpenState(dbPath string) (*StateDB, error) {
	db, err := sql.Open("sqlite3", dbPath)
	if err != nil {
		return nil, fmt.Errorf("open sqlite: %w", err)
	}
	if err := db.Ping(); err != nil {
		return nil, fmt.Errorf("ping sqlite: %w", err)
	}
	if err := migrate(db); err != nil {
		return nil, fmt.Errorf("migrate: %w", err)
	}
	return &StateDB{db: db}, nil
}

// Close closes the database connection.
func (s *StateDB) Close() error {
	return s.db.Close()
}

func migrate(db *sql.DB) error {
	stmt := `CREATE TABLE IF NOT EXISTS contracts (
		chain            TEXT NOT NULL,
		address          TEXT NOT NULL,
		contract_name    TEXT,
		compiler_version TEXT,
		optimization     INTEGER DEFAULT 0,
		runs             INTEGER DEFAULT 0,
		evm_version      TEXT,
		license_type     TEXT,
		proxy            INTEGER DEFAULT 0,
		implementation   TEXT,
		downloaded       INTEGER DEFAULT 0,
		compiled         INTEGER DEFAULT 0,
		slither_done     INTEGER DEFAULT 0,
		bytecode_done    INTEGER DEFAULT 0,
		analyzed         INTEGER DEFAULT 0,
		bytecode_hash    TEXT,
		created_at       TEXT,
		updated_at       TEXT,
		PRIMARY KEY (chain, address)
	);`
	_, err := db.Exec(stmt)
	return err
}

// UpsertContract inserts or updates a contract's state.
func (s *StateDB) UpsertContract(cs ContractState) error {
	now := time.Now().UTC().Format(time.RFC3339)
	if cs.CreatedAt == "" {
		cs.CreatedAt = now
	}
	cs.UpdatedAt = now

	stmt := `INSERT INTO contracts (
		chain, address, contract_name, compiler_version,
		optimization, runs, evm_version, license_type,
		proxy, implementation,
		downloaded, compiled, slither_done, bytecode_done, analyzed,
		bytecode_hash, created_at, updated_at
	) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
	ON CONFLICT(chain, address) DO UPDATE SET
		contract_name    = excluded.contract_name,
		compiler_version = excluded.compiler_version,
		optimization     = excluded.optimization,
		runs             = excluded.runs,
		evm_version      = excluded.evm_version,
		license_type     = excluded.license_type,
		proxy            = excluded.proxy,
		implementation   = excluded.implementation,
		downloaded       = excluded.downloaded,
		compiled         = excluded.compiled,
		slither_done     = excluded.slither_done,
		bytecode_done    = excluded.bytecode_done,
		analyzed         = excluded.analyzed,
		bytecode_hash    = excluded.bytecode_hash,
		updated_at       = excluded.updated_at;`

	_, err := s.db.Exec(stmt,
		cs.Chain, cs.Address, cs.ContractName, cs.CompilerVersion,
		cs.Optimization, cs.Runs, cs.EVMVersion, cs.LicenseType,
		cs.Proxy, cs.Implementation,
		cs.Downloaded, cs.Compiled, cs.SlitherDone, cs.BytecodeDone, cs.Analyzed,
		cs.BytecodeHash, cs.CreatedAt, cs.UpdatedAt,
	)
	return err
}

// GetContractsByStatus returns contracts matching the given status flags for a chain.
// Pass -1 for any status field to skip filtering on that field (wildcard).
func (s *StateDB) GetContractsByStatus(chain string, downloaded, compiled, slitherDone, bytecodeDone, analyzed int) ([]ContractState, error) {
	query := `SELECT chain, address, contract_name, compiler_version,
		        optimization, runs, evm_version, license_type,
		        proxy, implementation,
		        downloaded, compiled, slither_done, bytecode_done, analyzed,
		        bytecode_hash, created_at, updated_at
		 FROM contracts
		 WHERE chain = ?`
	args := []interface{}{chain}

	if downloaded >= 0 {
		query += " AND downloaded = ?"
		args = append(args, downloaded)
	}
	if compiled >= 0 {
		query += " AND compiled = ?"
		args = append(args, compiled)
	}
	if slitherDone >= 0 {
		query += " AND slither_done = ?"
		args = append(args, slitherDone)
	}
	if bytecodeDone >= 0 {
		query += " AND bytecode_done = ?"
		args = append(args, bytecodeDone)
	}
	if analyzed >= 0 {
		query += " AND analyzed = ?"
		args = append(args, analyzed)
	}
	query += " ORDER BY address"

	rows, err := s.db.Query(query, args...)

	if err != nil {
		return nil, err
	}
	defer rows.Close()

	var results []ContractState
	for rows.Next() {
		var cs ContractState
		if err := rows.Scan(
			&cs.Chain, &cs.Address, &cs.ContractName, &cs.CompilerVersion,
			&cs.Optimization, &cs.Runs, &cs.EVMVersion, &cs.LicenseType,
			&cs.Proxy, &cs.Implementation,
			&cs.Downloaded, &cs.Compiled, &cs.SlitherDone, &cs.BytecodeDone, &cs.Analyzed,
			&cs.BytecodeHash, &cs.CreatedAt, &cs.UpdatedAt,
		); err != nil {
			return nil, err
		}
		results = append(results, cs)
	}
	return results, rows.Err()
}

// GetContractsForEvmFlow returns contracts ready for evmflow analysis (downloaded, compiled, not yet analyzed).
func (s *StateDB) GetContractsForEvmFlow(chain string) ([]ContractState, error) {
	rows, err := s.db.Query(
		`SELECT chain, address, contract_name, compiler_version,
		        optimization, runs, evm_version, license_type,
		        proxy, implementation,
		        downloaded, compiled, slither_done, bytecode_done, analyzed,
		        bytecode_hash, created_at, updated_at
		 FROM contracts
		 WHERE chain = ?
		   AND downloaded = 1
		   AND compiled = 1
		   AND analyzed = 0
		 ORDER BY address`,
		chain,
	)
	if err != nil {
		return nil, err
	}
	defer rows.Close()

	var results []ContractState
	for rows.Next() {
		var cs ContractState
		if err := rows.Scan(
			&cs.Chain, &cs.Address, &cs.ContractName, &cs.CompilerVersion,
			&cs.Optimization, &cs.Runs, &cs.EVMVersion, &cs.LicenseType,
			&cs.Proxy, &cs.Implementation,
			&cs.Downloaded, &cs.Compiled, &cs.SlitherDone, &cs.BytecodeDone, &cs.Analyzed,
			&cs.BytecodeHash, &cs.CreatedAt, &cs.UpdatedAt,
		); err != nil {
			return nil, err
		}
		results = append(results, cs)
	}
	return results, rows.Err()
}

// GetContractsForComparison returns contracts ready for comparison (both evmlisa and evmflow done).
func (s *StateDB) GetContractsForComparison(chain string) ([]ContractState, error) {
	rows, err := s.db.Query(
		`SELECT chain, address, contract_name, compiler_version,
		        optimization, runs, evm_version, license_type,
		        proxy, implementation,
		        downloaded, compiled, slither_done, bytecode_done, analyzed,
		        bytecode_hash, created_at, updated_at
		 FROM contracts
		 WHERE chain = ?
		   AND downloaded = 1
		   AND compiled = 1
		   AND slither_done = 1
		   AND analyzed = 1
		 ORDER BY address`,
		chain,
	)
	if err != nil {
		return nil, err
	}
	defer rows.Close()

	var results []ContractState
	for rows.Next() {
		var cs ContractState
		if err := rows.Scan(
			&cs.Chain, &cs.Address, &cs.ContractName, &cs.CompilerVersion,
			&cs.Optimization, &cs.Runs, &cs.EVMVersion, &cs.LicenseType,
			&cs.Proxy, &cs.Implementation,
			&cs.Downloaded, &cs.Compiled, &cs.SlitherDone, &cs.BytecodeDone, &cs.Analyzed,
			&cs.BytecodeHash, &cs.CreatedAt, &cs.UpdatedAt,
		); err != nil {
			return nil, err
		}
		results = append(results, cs)
	}
	return results, rows.Err()
}

// StatusCounts returns counts of contracts at each stage for a chain.
func (s *StateDB) StatusCounts(chain string) (map[string]int, error) {
	row := s.db.QueryRow(
		`SELECT
			COUNT(*) AS total,
			SUM(CASE WHEN downloaded = 1 THEN 1 ELSE 0 END) AS downloaded,
			SUM(CASE WHEN compiled = 1 THEN 1 ELSE 0 END) AS compiled,
			SUM(CASE WHEN slither_done = 1 THEN 1 ELSE 0 END) AS slither_done,
			SUM(CASE WHEN bytecode_done = 1 THEN 1 ELSE 0 END) AS bytecode_done,
			SUM(CASE WHEN analyzed = 1 THEN 1 ELSE 0 END) AS analyzed
		 FROM contracts
		 WHERE chain = ?`,
		chain,
	)

	var total, downloaded, compiled, slitherDone, bytecodeDone, analyzed int
	if err := row.Scan(&total, &downloaded, &compiled, &slitherDone, &bytecodeDone, &analyzed); err != nil {
		if err == sql.ErrNoRows {
			return map[string]int{"total": 0, "downloaded": 0, "compiled": 0, "slither": 0, "bytecode": 0, "compared": 0}, nil
		}
		return nil, err
	}

	return map[string]int{
		"total":      total,
		"downloaded": downloaded,
		"compiled":   compiled,
		"slither":    slitherDone,
		"bytecode":   bytecodeDone,
		"compared":   analyzed,
	}, nil
}

// MarkFailed sets a specific stage to -1 (failed) for a contract.
func (s *StateDB) MarkFailed(chain, address, stage string) error {
	validStages := map[string]string{
		"downloaded":    "downloaded",
		"compiled":      "compiled",
		"slither_done":  "slither_done",
		"bytecode_done": "bytecode_done",
		"analyzed":      "analyzed",
	}
	column, ok := validStages[stage]
	if !ok {
		return fmt.Errorf("unknown stage: %s", stage)
	}
	now := time.Now().UTC().Format(time.RFC3339)
	_, err := s.db.Exec(
		fmt.Sprintf(`UPDATE contracts SET %s = -1, updated_at = ? WHERE chain = ? AND address = ?`, column),
		now, chain, address,
	)
	return err
}

// SetStage sets a specific stage value for a contract.
func (s *StateDB) SetStage(chain, address, stage string, value int) error {
	validStages := map[string]string{
		"downloaded":    "downloaded",
		"compiled":      "compiled",
		"slither_done":  "slither_done",
		"bytecode_done": "bytecode_done",
		"analyzed":      "analyzed",
	}
	column, ok := validStages[stage]
	if !ok {
		return fmt.Errorf("unknown stage: %s", stage)
	}
	now := time.Now().UTC().Format(time.RFC3339)
	_, err := s.db.Exec(
		fmt.Sprintf(`UPDATE contracts SET %s = ?, updated_at = ? WHERE chain = ? AND address = ?`, column),
		value, now, chain, address,
	)
	return err
}

// GetContract retrieves a single contract by chain and address.
// Returns nil if not found (not an error).
func (s *StateDB) GetContract(chain, address string) (*ContractState, error) {
	var cs ContractState
	err := s.db.QueryRow(
		`SELECT chain, address, contract_name, compiler_version,
		        optimization, runs, evm_version, license_type,
		        proxy, implementation,
		        downloaded, compiled, slither_done, bytecode_done, analyzed,
		        bytecode_hash, created_at, updated_at
		 FROM contracts
		 WHERE chain = ? AND address = ?`,
		chain, address,
	).Scan(
		&cs.Chain, &cs.Address, &cs.ContractName, &cs.CompilerVersion,
		&cs.Optimization, &cs.Runs, &cs.EVMVersion, &cs.LicenseType,
		&cs.Proxy, &cs.Implementation,
		&cs.Downloaded, &cs.Compiled, &cs.SlitherDone, &cs.BytecodeDone, &cs.Analyzed,
		&cs.BytecodeHash, &cs.CreatedAt, &cs.UpdatedAt,
	)
	if err == sql.ErrNoRows {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	return &cs, nil
}
