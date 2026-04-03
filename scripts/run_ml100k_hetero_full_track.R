#!/usr/bin/env Rscript

script_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", script_args, value = TRUE)
if (length(file_arg) > 0L) {
  script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1L])))
} else {
  script_dir <- normalizePath(getwd())
}

repo_root <- normalizePath(file.path(script_dir, ".."))

# 1) Train/recover on full MovieLens (heterogeneous only)
Sys.setenv(MC_ML100K_SCOPE = "full")
source(file.path(repo_root, "src", "heterogeneous", "main.R"))

# 2) Generate downstream heterogeneous plots for full run only
Sys.setenv(MC_HETERO_PLOT_SCOPE = "full")
source(file.path(repo_root, "src", "heterogeneous", "Plotting.R"))

# 3) Generate r=3,k=3 heatmap for full run
source(file.path(repo_root, "src", "common", "plot_ml100k_recovered_r3k3_heatmap.R"))
