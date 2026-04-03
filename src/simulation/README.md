# Simulation

Standalone numerical simulation scripts comparing:

- `homo`: Homogeneous missingness baseline
- `hetero_oracleP`: Heterogeneous oracle-P weighting

Outputs are written to `results/simulation/summaries/simulation_<name>/` or `results/simulation/grid_reports/simulation_grid_report_<name>/`.

## Directory

```text
src/simulation/
  README.md
  run_experiment.R
  config.R
  generate_truth.R
  generate_mask.R
  algorithms.R
  metrics.R
  utils_io.R
  plot_grid.R
```

## Experiment Modes

- `--mode sanity`: `n=320`, `seed=2025`
- `--mode large`: `n in {320, 640}`, `seed in {2025, 2026}`
- `--mode mega`: `n=5000`, `seed=2025`
- `--mode grid`: general heterogeneous missingness via `P = Z B Z^T`

Heterogeneous missingness uses k-block structure:

- `Z in {0,1}^{n x k}`: membership block matrix
- `B in [0,1]^{k x k}`
- `P = Z B Z^T`
- `diag/off` is a special case of `B`

Default settings:

- `truth_case in {homogeneous, heterogeneous}`
- `algorithm in {homo, hetero_oracleP}`
- `matrix_case = two_block_advantage`

## Running

```bash
Rscript src/simulation/run_experiment.R --mode sanity
Rscript src/simulation/run_experiment.R --mode large
Rscript src/simulation/run_experiment.R --mode mega
Rscript src/simulation/run_experiment.R --mode grid --name grid_report
```

Override parameters as needed:

```bash
Rscript src/simulation/run_experiment.R --mode sanity --max_iter 300 --eta 5e-5 --name smoke
```

Re-generate grid plots independently:

```bash
Rscript src/simulation/plot_grid.R --dir results/simulation/grid_reports/simulation_grid_report_grid_report
```

## Key Design

- Two-block advantage truth:
  - `X = [1, s]` where `s_i = +1 / -1`
  - `M^* = X diag(base_level, contrast) X^T + E`
- Homogeneous mask: `P_ij = p_homo`
- Heterogeneous mask:
  - `P = Z B Z^T`
  - `B_mode = diag_off`: `diag(B) = diag`, off-diagonal = `off`
  - `B_mode = random_sym`: symmetric random perturbation on top of `diag_off`
- Heterogeneity level (missingness heterogeneity strength):
  - For `k=2, B_mode=diag_off`: `heterogeneity_level = diag - off`
  - Extension hooks for `sd(B)` or `sd(P)` are available
- All probabilities are clipped via `clip_probabilities(..., pmin)` to avoid `P=0`
- Low-probability region defined as the bottom quantile of `P` (default `q_low = 0.20`)

## Large-Scale Constraints

- When `n >= 1500`, no large matrices are saved to disk
- Metrics are computed via Monte Carlo sampling
- Key outputs per run:
  - `summary.csv`
  - `aggregated_metrics.csv`
  - `runs/<run_id>/config.json`
  - `runs/<run_id>/metrics.csv`
  - `runs/<run_id>/loss_history.csv`
  - `runs/<run_id>/logs.txt`
  - `slides_2pages.tex`

## Grid Output

`--mode grid` writes to `results/simulation/grid_reports/simulation_grid_report_<name>/`:

- `grid_results.csv`: run-level results
- `grid_aggregated.csv`: aggregated mean/sd by `(n, truth_case, p/k/diag/off/heterogeneity_level/B_mode, algorithm)`
- `plots/heterogeneity_level_lowprob_rmse.png` (main figure, `k=2, diag_off`)
- `plots/hetero_off_sweep_lowprob_rmse.png`
- `plots/homo_p_sweep_missing_rmse.png`

Example k-block grid command:

```bash
Rscript src/simulation/run_experiment.R --mode grid --name smoke_kblock \
  --grid_n_list 500 \
  --grid_k_list 2 \
  --grid_diag_list 0.9 \
  --grid_off_list 0.2 \
  --grid_B_mode_list diag_off \
  --grid_seeds_small 2025 \
  --max_iter 2 \
  --mc_samples_full 1000 \
  --mc_samples_missing 1000 \
  --mc_samples_low 1000 \
  --mc_samples_observed 1000
```

To explicitly run a homogeneous p sweep, pass `--grid_p_list`:

```bash
Rscript src/simulation/run_experiment.R --mode grid --name homo_grid \
  --grid_n_list 500,5000 \
  --grid_p_list 0.3,0.5,0.7
```
