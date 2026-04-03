# Matrix Completion Project

This repository contains research code for matrix completion experiments, including:

- MovieLens 100K real-data experiments (homogeneous vs heterogeneous missingness)
- Numerical simulation pipelines (`src/simulation/`)
- Plotting and report generation scripts

## Project Structure

```text
.
├── src/
│   ├── common/           # Shared algorithm/data helpers
│   ├── homogeneous/      # Homogeneous MovieLens pipeline
│   ├── heterogeneous/    # Heterogeneous MovieLens pipeline
│   ├── simulation/       # Numerical simulation framework
│   └── utils/            # Shared path helpers
├── data/
│   ├── raw/              # Raw datasets (immutable inputs)
│   │   └── ml-100k/
│   └── processed/        # Optional derived datasets
├── results/
│   ├── ml100k/           # Formal MovieLens experiment outputs
│   │   ├── homogeneous/
│   │   ├── heterogeneous/
│   │   └── figures/
│   ├── simulation/       # Formal numerical simulation outputs
│   │   ├── grid_reports/
│   │   └── key_result/
│   └── diagnostics/      # Diagnostics and aggregated helper outputs
├── archive/              # Historical/smoke/sanity/tmp artifacts
├── scripts/              # Unified runnable entry scripts
└── docs/                 # Notes and documentation
```

## Entry Scripts

```bash
# MovieLens
Rscript scripts/run_ml100k_homo.R
Rscript scripts/run_ml100k_hetero.R
Rscript scripts/run_ml100k_hetero_full.R
Rscript scripts/run_ml100k_hetero_full_track.R

# Numerical simulation (grid mode)
Rscript scripts/run_simulation_grid.R

# Metrics collection
Rscript scripts/collect_metrics.R
```

## Core Code Locations

- Shared preprocessing and numerical helpers:
  - `src/common/data_preprocessing.R`
  - `src/common/initialization.R`
  - `src/common/rank_estimation.R`
  - `src/common/gradient_descent_rcpp.cpp`
- Real-data training pipelines:
  - `src/homogeneous/main.R`
  - `src/heterogeneous/main.R`
- Simulation framework:
  - `src/simulation/run_experiment.R`
  - `src/simulation/config.R`
- Shared path resolution:
  - `src/utils/paths.R`

## Results Convention

- MovieLens formal outputs: `results/ml100k/`
- Simulation outputs: `results/simulation/`
- Temporary diagnostics: `results/diagnostics/`
- Historical/smoke/sanity/tmp artifacts: `archive/`

## Two-Track Workflow

- **MovieLens application**:
  - Data: `data/raw/ml-100k/`
  - Core code: `src/homogeneous/`, `src/heterogeneous/`
  - Entry scripts: `scripts/run_ml100k_homo.R`, `scripts/run_ml100k_hetero*.R`
  - Outputs: `results/ml100k/`

- **Numerical simulations**:
  - Core code: `src/simulation/`
  - Entry script: `scripts/run_simulation_grid.R`
  - Outputs: `results/simulation/`

## Notes

- Raw input datasets are stored under `data/raw/`.
- Avoid writing new experiment outputs into the top-level `results/` root directly.
- Prefer shell-friendly names for new experiment folders (e.g., `r3_k3`, `n500_seed2025`).
