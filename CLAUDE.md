# CLAUDE.md

This file provides repository guidance for coding agents.

## Project Overview

Research-focused R project for matrix completion with:

- MovieLens 100K real-data pipelines (homogeneous and heterogeneous)
- Numerical simulation pipelines (`src/simulation/`)
- RcppArmadillo-based optimization core (MovieLens track only)

## Main Entry Commands

```r
# MovieLens homogeneous
source("scripts/run_ml100k_homo.R")

# MovieLens heterogeneous
source("scripts/run_ml100k_hetero.R")

# Simulation (grid mode, produces RMSE vs heterogeneity plots)
source("scripts/run_simulation_grid.R")
```

## Core Paths

- Shared code: `src/common/`
- MovieLens pipelines: `src/homogeneous/`, `src/heterogeneous/`
- Simulation pipelines: `src/simulation/`
- Path helper: `src/utils/paths.R`
- Raw data: `data/raw/ml-100k/`
- Formal outputs: `results/ml100k/`, `results/simulation/`
- Historical/debug outputs: `archive/`

## C++ Component

```r
Rcpp::sourceCpp("src/common/gradient_descent_rcpp.cpp")
```

## Required R Packages

```r
install.packages(c("tidyr", "dplyr", "Matrix", "ggplot2", "RcppArmadillo"))
```

## Notes

- Keep algorithm logic unchanged when doing structure-only maintenance.
- Prefer writing new outputs under `results/ml100k` or `results/simulation`.
- Put smoke/sanity/tmp/history artifacts under `archive/`.
