#!/usr/bin/env Rscript

script_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", script_args, value = TRUE)
if (length(file_arg) > 0L) {
  script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1L])))
} else {
  script_dir <- normalizePath(getwd())
}

repo_root <- normalizePath(file.path(script_dir, ".."))
results_root <- file.path(repo_root, "results")
out_dir <- file.path(results_root, "diagnostics")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

patterns <- c(
  "summary\\.csv$",
  "aggregated_metrics\\.csv$",
  "hyperparameters_.*\\.csv$",
  "metrics\\.csv$"
)

all_files <- list.files(results_root, recursive = TRUE, full.names = TRUE)
metric_files <- all_files[Reduce(`|`, lapply(patterns, function(p) grepl(p, all_files)))]
metric_files <- metric_files[file.exists(metric_files)]
metric_files <- metric_files[!grepl("^\\.DS_Store$", basename(metric_files))]

if (length(metric_files) == 0L) {
  catalog <- data.frame(
    relative_path = character(0),
    rows = integer(0),
    cols = integer(0),
    modified_time = character(0),
    stringsAsFactors = FALSE
  )
} else {
  catalog <- do.call(rbind, lapply(metric_files, function(path) {
    df <- tryCatch(read.csv(path, check.names = FALSE), error = function(e) NULL)
    info <- file.info(path)
    data.frame(
      relative_path = sub(paste0("^", normalizePath(repo_root), "/"), "", normalizePath(path)),
      rows = if (is.null(df)) NA_integer_ else nrow(df),
      cols = if (is.null(df)) NA_integer_ else ncol(df),
      modified_time = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  }))
}

catalog <- catalog[order(catalog$relative_path), , drop = FALSE]
out_path <- file.path(out_dir, "metrics_catalog.csv")
write.csv(catalog, out_path, row.names = FALSE)
cat(sprintf("Wrote %s (%d rows)\n", out_path, nrow(catalog)))
