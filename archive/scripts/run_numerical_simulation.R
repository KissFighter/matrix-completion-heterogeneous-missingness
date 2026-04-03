#!/usr/bin/env Rscript

script_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", script_args, value = TRUE)
if (length(file_arg) > 0L) {
  script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1L])))
} else {
  script_dir <- normalizePath(getwd())
}

repo_root <- normalizePath(file.path(script_dir, ".."))
source(file.path(repo_root, "numerical_simulation", "run_batch_experiments.R"))
