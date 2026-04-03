# Project Reorganization Changelog (2026-04-02)

## Scope and Constraints
- Goal: restructure project folders for research project management.
- Hard constraints followed:
  - No file deletion.
  - Move/archive first, then fix paths.
  - No core algorithm logic rewrite.
  - Keep project runnable.

## 0) Protection First
- Full backup created:
  - `backup_before_reorg_20260402/`
- "Before" hierarchy snapshot created:
  - `docs/notes/PROJECT_FILE_HIERARCHY_BEFORE.md`

## 1) Directory Mapping (Before -> After)

### Documentation
| Before | After | Notes |
|---|---|---|
| `MatrixCompletion.Rmd` | `docs/MatrixCompletion.Rmd` | moved |
| `PROJECT_FILE_HIERARCHY.md` | `docs/PROJECT_FILE_HIERARCHY.md` | moved |

### Raw Data
| Before | After | Notes |
|---|---|---|
| `data/ml-100k/` | `data/raw/ml-100k/` | moved |
| `GSE223066_split-pipe_outputs/` | `data/raw/GSE223066_split-pipe_outputs/` | moved |

### Source Code
| Before | After | Notes |
|---|---|---|
| `shared/` | `src/common/` | moved |
| `homogeneous/` | `src/homogeneous/` | moved |
| `heterogeneous/` | `src/heterogeneous/` | moved |
| (new) | `src/utils/paths.R` | added path helper |

### Runtime Entrypoints
| Before | After | Notes |
|---|---|---|
| scattered manual starts | `scripts/run_ml100k_homo.R` | new thin wrapper |
| scattered manual starts | `scripts/run_ml100k_hetero.R` | new thin wrapper |
| scattered manual starts | `scripts/run_synthetic.R` | new thin wrapper |
| scattered manual starts | `scripts/collect_metrics.R` | new diagnostics collector |

### MovieLens Results
| Before | After | Notes |
|---|---|---|
| `results/data_homo/` | `results/ml100k/homogeneous/` | moved |
| `results/data_hetero/` | `results/ml100k/heterogeneous/` | moved |
| `results/plots_homo/` | `results/ml100k/figures/` | merged |
| `results/plots_hetero/` | `results/ml100k/figures/` | merged |
| `results/ml100k_sparsity_heatmap.png` | `results/ml100k/figures/ml100k_sparsity_heatmap.png` | moved |

### Synthetic Results
| Before | After | Notes |
|---|---|---|
| `results/synthetic/` (old flat content) | `results/synthetic/simple/` | formal simple outputs |
| `results/synthetic2_grid_report_*` | `results/synthetic/grid_reports/synthetic2_grid_report_*` | formal grid reports |
| `results/synthetic_comparison*` | `results/synthetic/summaries/synthetic_comparison*` | formal summaries |
| `results/synthetic2_report*` | `results/synthetic/summaries/synthetic2_report*` | formal summaries |

### Archive Split
| Before | After | Notes |
|---|---|---|
| `results/synthetic2_archive_20260307_140810/` | `archive/legacy_snapshots/synthetic2_archive_20260307_140810/` | historical snapshot |
| smoke-like directories under archive snapshot | `archive/smoke_tests/` | regrouped by type |
| sanity-like directories under archive snapshot | `archive/sanity_checks/` | regrouped by type |
| tmp-check directories under archive snapshot | `archive/temp_reports/` | regrouped by type |

## 2) Path Fixes Applied (Code and Docs)

### Core runtime path fixes
- `src/common/data_preprocessing.R`
  - data root to `data/raw/ml-100k`.
  - removed dependence on old `setwd("../data/ml-100k")` style.
- `src/homogeneous/main.R`
  - source paths switched to `src/common/*`.
  - output root switched from `results/data_homo` to `results/ml100k/homogeneous`.
  - uses `src/utils/paths.R` for repo-root-safe resolution.
- `src/heterogeneous/main.R`
  - source paths switched to `src/common/*`.
  - output root switched from `results/data_hetero` to `results/ml100k/heterogeneous`.
  - uses `src/utils/paths.R`.
- `src/homogeneous/Plotting.R`
  - input root switched to `results/ml100k/homogeneous`.
  - output root switched to `results/ml100k/figures`.
- `src/heterogeneous/Plotting.R`
  - input root switched to `results/ml100k/heterogeneous`.
  - output root switched to `results/ml100k/figures`.
- `src/heterogeneous/thresholding.R`
  - source path aligned to new `src/common` layout.
- `src/common/plot_ml100k_sparsity.R`
  - input path switched to `data/raw/ml-100k/u.data`.
  - output path switched to `results/ml100k/figures/`.
- `src/common/plot_ml100k_recovered_r3k3_heatmap.R`
  - reads from new `results/ml100k/heterogeneous/...` path.

### Synthetic pipeline path fixes
- `synthetic/run_batch_experiments.R`
  - sources from `src/common/*`.
  - summary output roots aligned to `results/synthetic/summaries/*`.
- `synthetic2/utils_io.R`
  - `build_results_root()` now targets:
    - `results/synthetic/grid_reports/synthetic2_grid_report_<name>`
    - `results/synthetic/summaries/synthetic2_<name>`
- `synthetic2/build_report_slides.R`
  - default report input paths updated to new summaries layout.
- `synthetic2/plot_grid.R`
  - usage/help paths updated.
- `synthetic2/README.md`
  - output path docs updated.

### Supporting docs updates
- `README.md` rewritten with new structure and unified scripts.
- `CLAUDE.md` path references updated.
- Added `results/README.md` and `archive/README.md`.

## 3) Post-Reorg Hierarchy Artifacts
- Reorg tree snapshot:
  - `docs/PROJECT_FILE_HIERARCHY_AFTER.md`
- Detailed change log (this file):
  - `docs/REORG_CHANGELOG_20260402.md`

## 4) Minimal Run Validation (Executed)
All checks were executed on 2026-04-02 and completed successfully (`ALL_OK`).

- MovieLens homogeneous wrapper:
  - `MC_MAX_ITER_OVERRIDE=1 MC_CHUNK_SIZE_OVERRIDE=1 Rscript scripts/run_ml100k_homo.R`
- MovieLens heterogeneous wrapper:
  - `MC_MAX_ITER_OVERRIDE=1 MC_CHUNK_SIZE_OVERRIDE=1 Rscript scripts/run_ml100k_hetero.R`
- Synthetic wrapper smoke:
  - `Rscript scripts/run_synthetic.R --smoke-test`
- Synthetic2 small sanity:
  - `Rscript synthetic2/run_experiment.R --mode sanity --name reorg_smoke2 ...`
  - output confirmed in `results/synthetic/summaries/synthetic2_reorg_smoke2/`
- Plot scripts:
  - `Rscript src/common/plot_ml100k_sparsity.R`
  - `Rscript src/common/plot_ml100k_recovered_r3k3_heatmap.R`
  - `Rscript src/homogeneous/Plotting.R`
  - `Rscript src/heterogeneous/Plotting.R`
- Rmd availability check:
  - `Rscript -e "knitr::knit('docs/MatrixCompletion.Rmd', output=tempfile(fileext='.md'), quiet=TRUE)"`

## 5) Known Warnings and Manual-Risk Items
- `docs/MatrixCompletion.Rmd` knit emits warning: unknown engine `code`.
  - Not introduced by this reorg; path-level execution still works.
- Plotting scripts emit non-blocking ggplot warnings (`size` deprecated, ggrepel overlap).
- Some historical result CSVs store absolute `result_dir` strings.
  - Bulk replacements were applied for known old roots.
  - These are metadata fields (not core training logic), but still worth manual spot-check if downstream parsers rely on exact strings.
- Existing deep experiment folder names with parentheses were intentionally preserved (low-risk policy, avoid breaking scripts).

## 6) No-Deletion Statement
- No files were intentionally deleted as part of this reorganization.
- Strategy used: backup -> move/merge/archive -> path fixes -> validation.
