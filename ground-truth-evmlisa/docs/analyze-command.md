# Analyze Command

The `analyze` command runs a two-phase pipeline to generate CFG ground-truth datasets.

## Overview

```bash
./cfg-ground-truth analyze [--phase <phase>]
```

The analyze pipeline processes downloaded contracts through stages:
1. **Compile** — Compile Solidity source to artifacts and bytecode
2. **EvmLisa** — Analyze deployed bytecode with Docker-based evmlisa tool

Run all phases with `--phase all` (default) or run individual phases with `--phase compile|evmlisa`.

## Phase: Compile

```bash
./cfg-ground-truth analyze --phase compile
```

Compiles all downloaded contracts using the appropriate `solc` compiler.

### What It Does

1. Queries state database for contracts marked `downloaded` but not yet `compiled`
2. For each contract:
   - Extracts compiler version from Etherscan metadata
   - Reads `standard-input.json` (Solidity JSON compilation input)
   - Attempts compilation with the metadata-specified compiler version
   - If that fails, tries the pragma version extracted from source code (fallback)
   - Logs detailed compiler error messages to stdout
3. Writes `compilation/artifacts.json` on success
4. Updates state database: marks as `compiled` on success, or `failed` on error

### Compiler Version Resolution

Version is determined in order of preference:
1. **Metadata version** — From Etherscan's reported compiler version
2. **Pragma version** (fallback) — Extracted from `pragma solidity X.Y.Z;` in source code
   - Used only if metadata version compilation fails
   - Handles cases where Etherscan metadata is outdated or incorrect

### Solc Binary Resolution

For the determined compiler version, the command locates the `solc` binary:
1. Checks `~/.solcx/<version>/solc` (solc-select standard location)
2. Checks `$PATH` for a matching `solc` binary
3. Falls back to available solc-select artifacts in `~/.solc-select/artifacts/`

### Error Handling

- **Parser errors** — Logged with line/column info from solc
- **EVM version incompatibility** — Skipped with warning (environmental issue, solc binary limitation)
- **Missing compiler** — Skipped with error message (solc not installed for that version)

### Output

Logs to stdout showing:
- Contracts pending compilation count
- Success: `[compile] OK 0x...` 
- Failure: `[compile] FAIL 0x... : N compiler errors` followed by detailed error messages
- Skips: `[compile] SKIP 0x... : reason`

Example:
```
[compile] 440 contracts pending
[compile] FAIL 0x082ab789...: metadata says 0.8.9, pragma says 0.8.27
[compile] OK 0x0ab42687... 
[compile] SKIP 0x3d95d44f... : EVM version not supported by solc 0.8.30 (environment issue)
```

### State Database Updates

Successful compilation:
- Sets `compiled` stage to `1` (true)

Failed compilation:
- Marks contract as failed for the `compiled` stage
- Contract will not be retried unless manually reset

## Phase: EvmLisa

```bash
./cfg-ground-truth analyze --phase evmlisa
```

Analyzes deployed bytecode with Docker-based evmlisa to extract control flow graphs (ground truth).

**Requires:** Contracts must be `compiled` first.

**Output:** Runs evmlisa via Docker, strips legend from DOT graphs, saves cleaned `.dot` files, parses DOT to extract blocks and edges, writes `evmlisa_cfg.json` with ground-truth CFG.

## Common Workflows

### Compile all downloaded contracts
```bash
./cfg-ground-truth analyze --phase compile
```

### Run full pipeline (compile + evmlisa)
```bash
./cfg-ground-truth analyze --phase all
```

This runs both phases in sequence, stopping on first failure.

## File Structure

Each contract's analysis is stored in `data/ethereum/<address>/`:

```
<address>/
├── standard-input.json          # Solidity compilation input
├── metadata.json                # Contract metadata from Etherscan
├── source/                      # Individual .sol files
├── compilation/
│   ├── artifacts.json           # Compiler output (created by compile phase)
│   └── asm.json                 # Assembly output (created by bytecode phase)
├── cfg_evmlisa/
│   ├── constructor.dot          # Cleaned EvmLisa constructor graph (legend stripped)
│   └── runtime.dot              # Cleaned EvmLisa runtime graph (legend stripped)
└── evmlisa_cfg.json             # Ground-truth CFG from DOT (created by evmlisa phase)
```

## Environment Requirements

- **solc** — Solidity compiler (for compile and bytecode phases)
  - Install versions: `solc-select install <version>`
  - Available versions: `solc-select versions`
- **Docker** — Container runtime (for evmlisa phase)
  - Install: https://docs.docker.com/get-docker/
  - Requires `local/evm-lisa:latest` image available
- **solc-select** — Version manager (for compiler installation)
  - Install: `pip install solc-select`
