package cmd

import (
	"context"
	"fmt"
	"log"
	"os/signal"
	"path/filepath"
	"strings"
	"syscall"
	"time"

	"github.com/spf13/cobra"

	"github.com/evmflow-security/etherscan-go/internal/analysis"
	"github.com/evmflow-security/etherscan-go/internal/compiler"
	"github.com/evmflow-security/etherscan-go/internal/storage"
)

var analyzePhase string

var analyzeCmd = &cobra.Command{
	Use:   "analyze",
	Short: "Run CFG analysis pipeline on downloaded contracts",
	RunE:  runAnalyze,
}

func init() {
	analyzeCmd.Flags().StringVar(&analyzePhase, "phase", "all", "pipeline phase: compile|evmlisa|evmflow|compare|all")
	rootCmd.AddCommand(analyzeCmd)
}

func runAnalyze(cmd *cobra.Command, args []string) error {
	ctx, cancel := signal.NotifyContext(cmd.Context(), syscall.SIGINT, syscall.SIGTERM)
	defer cancel()

	dbPath := filepath.Join(dataDir, "state", chain+".db")
	stateDB, err := storage.OpenState(dbPath)
	if err != nil {
		return fmt.Errorf("open state: %w", err)
	}
	defer stateDB.Close()

	switch analyzePhase {
	case "compile":
		return runPhaseCompile(ctx, stateDB)
	case "evmlisa":
		return runPhaseEvmLisa(ctx, stateDB)
	case "evmflow":
		return runPhaseEvmFlow(ctx, stateDB)
	case "compare":
		return runPhaseCompare(ctx, stateDB)
	case "all":
		if err := runPhaseCompile(ctx, stateDB); err != nil {
			return err
		}
		if err := runPhaseEvmLisa(ctx, stateDB); err != nil {
			return err
		}
		if err := runPhaseEvmFlow(ctx, stateDB); err != nil {
			return err
		}
		return runPhaseCompare(ctx, stateDB)
	default:
		return fmt.Errorf("unknown phase %q: use compile|evmlisa|evmflow|compare|all", analyzePhase)
	}
}

func runPhaseCompile(ctx context.Context, stateDB *storage.StateDB) error {
	contracts, err := stateDB.GetContractsByStatus(chain, 1, 0, 0, 0, 0)
	if err != nil {
		return err
	}
	log.Printf("[compile] %d contracts pending", len(contracts))

	for _, cs := range contracts {
		select {
		case <-ctx.Done():
			return ctx.Err()
		default:
		}

		version, err := compiler.NormalizeVersion(cs.CompilerVersion)
		if err != nil {
			log.Printf("[compile] SKIP %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "compiled")
			continue
		}

		solcBin, err := compiler.EnsureSolc(version)
		if err != nil {
			log.Printf("[compile] SKIP %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "compiled")
			continue
		}

		artifacts, err := compiler.CompileStandardJSON(dataDir, chain, cs.Address, solcBin)
		if err != nil {
			// Try pragma version as fallback if metadata version fails
			pragmaVersion := compiler.ExtractPragmaVersion(dataDir, chain, cs.Address)
			if pragmaVersion != "" {
				if normalized, err2 := compiler.NormalizeVersion(pragmaVersion); err2 == nil && normalized != version {
					log.Printf("[compile] %s: metadata version %s failed, trying pragma version %s", cs.Address, version, normalized)
					solcBin2, err3 := compiler.EnsureSolc(normalized)
					if err3 == nil {
						artifacts, err = compiler.CompileStandardJSON(dataDir, chain, cs.Address, solcBin2)
						if err == nil {
							log.Printf("[compile] success with pragma version %s", normalized)
						}
					}
				}
			}
			if err != nil {
				log.Printf("[compile] FAIL %s: %v", cs.Address, err)
				_ = stateDB.MarkFailed(chain, cs.Address, "compiled")
				continue
			}
		}

		if compiler.HasCompilationErrors(artifacts) {
			errs := compiler.CompilationErrors(artifacts)
			log.Printf("[compile] FAIL %s: %d compiler errors", cs.Address, len(errs))
			for _, err := range errs {
				log.Printf("[compile] %s: %s", cs.Address, err.FormattedMessage)
			}

			// Skip contracts with EVM version incompatibility (environmental issue)
			skipContract := false
			for _, err := range errs {
				if strings.Contains(err.FormattedMessage, "Invalid EVM version") {
					log.Printf("[compile] SKIP %s: EVM version not supported by solc %s (environment issue)", cs.Address, version)
					skipContract = true
					break
				}
			}
			if skipContract {
				_ = stateDB.MarkFailed(chain, cs.Address, "compiled")
				continue
			}

			_ = stateDB.MarkFailed(chain, cs.Address, "compiled")
			continue
		}

		_ = stateDB.SetStage(chain, cs.Address, "compiled", 1)
		log.Printf("[compile] OK %s", cs.Address)
	}
	return nil
}

func runPhaseEvmLisa(ctx context.Context, stateDB *storage.StateDB) error {
	// slither_done=0 means evmlisa hasn't run yet.
	// Don't filter on bytecode_done or analyzed (-1 = wildcard) since
	// evmflow may have set analyzed=1 before evmlisa completed.
	contracts, err := stateDB.GetContractsByStatus(chain, 1, 1, 0, -1, -1)
	if err != nil {
		return err
	}
	log.Printf("[evmlisa] %d contracts pending", len(contracts))

	for _, cs := range contracts {
		select {
		case <-ctx.Done():
			return ctx.Err()
		default:
		}

		// --- Normal (non-sound) baseline ---
		normalMetrics, err := analysis.ExtractEvmLisaDotMetrics(dataDir, chain, cs.Address, cs.ContractName, false)
		if err != nil {
			log.Printf("[evmlisa] FAIL %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "slither_done")
			continue
		}

		if err := storage.WriteJSON(dataDir, chain, cs.Address, "evmlisa_cfg.json", normalMetrics); err != nil {
			log.Printf("[evmlisa] FAIL write %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "slither_done")
			continue
		}

		// --- Sound baseline (all-jumpdest) ---
		soundMetrics, err := analysis.ExtractEvmLisaDotMetrics(dataDir, chain, cs.Address, cs.ContractName, true)
		if err != nil {
			log.Printf("[evmlisa-sound] FAIL %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "slither_done")
			continue
		}

		if err := storage.WriteJSON(dataDir, chain, cs.Address, "evmlisa_sound_cfg.json", soundMetrics); err != nil {
			log.Printf("[evmlisa-sound] FAIL write %s: %v", cs.Address, err)
			_ = stateDB.MarkFailed(chain, cs.Address, "slither_done")
			continue
		}

		_ = stateDB.SetStage(chain, cs.Address, "slither_done", 1)
		log.Printf("[evmlisa] OK %s normal=(b:%d,e:%d) sound=(b:%d,e:%d)",
			cs.Address,
			normalMetrics.Constructor.Blocks+normalMetrics.Runtime.Blocks,
			normalMetrics.Constructor.Edges+normalMetrics.Runtime.Edges,
			soundMetrics.Constructor.Blocks+soundMetrics.Runtime.Blocks,
			soundMetrics.Constructor.Edges+soundMetrics.Runtime.Edges)

		// Capture metadata for reproducibility
		evmStartTime := time.Now().Add(-10 * time.Second) // Approximate timing
		if err := captureEvmLisaMetadata(dataDir, chain, cs.Address, normalMetrics, evmStartTime); err != nil {
			log.Printf("[evmlisa] WARN metadata capture failed: %v", err)
		}
	}
	return nil
}

func runPhaseEvmFlow(ctx context.Context, stateDB *storage.StateDB) error {
	contracts, err := stateDB.GetContractsForEvmFlow(chain)
	if err != nil {
		return err
	}
	log.Printf("[evmflow] %d contracts pending", len(contracts))

	for _, cs := range contracts {
		select {
		case <-ctx.Done():
			return ctx.Err()
		default:
		}

		startTime := time.Now()
		output, err := analysis.ExtractEvmFlowCFG(dataDir, chain, cs.Address, cs.ContractName)
		if err != nil {
			log.Printf("[evmflow] FAIL %s: %v", cs.Address, err)
			continue
		}

		if err := storage.WriteJSON(dataDir, chain, cs.Address, "evmflow_output.json", output); err != nil {
			log.Printf("[evmflow] FAIL write %s: %v", cs.Address, err)
			continue
		}

		_ = stateDB.SetStage(chain, cs.Address, "analyzed", 1)
		log.Printf("[evmflow] OK %s (blocks: %d, vulns: %d)", cs.Address, output.BlockCount, len(output.Vulnerabilities))

		// Capture metadata
		if err := captureEvmFlowMetadata(dataDir, chain, cs.Address, output, startTime); err != nil {
			log.Printf("[evmflow] WARN metadata capture failed: %v", err)
		}
	}
	return nil
}

func runPhaseCompare(ctx context.Context, stateDB *storage.StateDB) error {
	contracts, err := stateDB.GetContractsForComparison(chain)
	if err != nil {
		return err
	}
	log.Printf("[compare] %d contracts pending", len(contracts))

	for _, cs := range contracts {
		select {
		case <-ctx.Done():
			return ctx.Err()
		default:
		}

		// Read evmflow output (shared across both baselines)
		var evmflowOut analysis.EvmFlowOutput
		if err := storage.ReadJSON(dataDir, chain, cs.Address, "evmflow_output.json", &evmflowOut); err != nil {
			log.Printf("[compare] FAIL read evmflow_output %s: %v", cs.Address, err)
			continue
		}

		// --- Normal (non-sound) baseline comparison ---
		var normalMetrics analysis.EvmLisaDotMetrics
		if err := storage.ReadJSON(dataDir, chain, cs.Address, "evmlisa_cfg.json", &normalMetrics); err != nil {
			log.Printf("[compare] FAIL read evmlisa_cfg %s: %v", cs.Address, err)
			continue
		}

		normalCompare := analysis.CompareCFGTools(&normalMetrics, &evmflowOut)
		normalCompare.Tool1Name = "evmlisa"

		if err := storage.WriteJSON(dataDir, chain, cs.Address, "cfg_comparison.json", normalCompare); err != nil {
			log.Printf("[compare] FAIL write normal comparison %s: %v", cs.Address, err)
			continue
		}

		log.Printf("[compare] normal %s (matched: %d, spurious: %d, missing: %d)",
			cs.Address,
			normalCompare.AggregatedMetrics.MatchedEdges,
			normalCompare.AggregatedMetrics.SpuriousEdges,
			normalCompare.AggregatedMetrics.MissingEdges)

		// --- Sound baseline comparison ---
		var soundMetrics analysis.EvmLisaDotMetrics
		if err := storage.ReadJSON(dataDir, chain, cs.Address, "evmlisa_sound_cfg.json", &soundMetrics); err != nil {
			log.Printf("[compare] FAIL read evmlisa_sound_cfg %s: %v", cs.Address, err)
			continue
		}

		soundCompare := analysis.CompareCFGTools(&soundMetrics, &evmflowOut)
		soundCompare.Tool1Name = "evmlisa-sound"

		if err := storage.WriteJSON(dataDir, chain, cs.Address, "cfg_comparison_sound.json", soundCompare); err != nil {
			log.Printf("[compare] FAIL write sound comparison %s: %v", cs.Address, err)
			continue
		}

		log.Printf("[compare] sound %s (matched: %d, spurious: %d, missing: %d)",
			cs.Address,
			soundCompare.AggregatedMetrics.MatchedEdges,
			soundCompare.AggregatedMetrics.SpuriousEdges,
			soundCompare.AggregatedMetrics.MissingEdges)

		// Capture comparison metadata
		if err := captureComparisonMetadata(dataDir, chain, cs.Address, normalCompare); err != nil {
			log.Printf("[compare] WARN metadata capture failed: %v", err)
		}
	}
	return nil
}
