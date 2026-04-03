#!/usr/bin/env Rscript

script_dir <- local({
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", args[grepl(file_arg, args)])
  if (length(file_path) > 0L) {
    dirname(normalizePath(file_path[1L]))
  } else {
    normalizePath(getwd())
  }
})

source(file.path(script_dir, "utils_io.R"))

parse_plot_grid_args <- function(args) {
  parsed <- list()
  index <- 1L

  while (index <= length(args)) {
    key <- args[[index]]
    if (!startsWith(key, "--")) {
      stop(sprintf("Unexpected argument: %s", key))
    }

    key <- substring(key, 3L)
    if (index == length(args)) {
      stop(sprintf("Missing value for --%s", key))
    }

    parsed[[key]] <- args[[index + 1L]]
    index <- index + 2L
  }

  parsed
}

main <- function() {
  args <- parse_plot_grid_args(commandArgs(trailingOnly = TRUE))
  if (is.null(args$dir) || !nzchar(args$dir)) {
    stop("Usage: Rscript src/simulation/plot_grid.R --dir results/simulation/grid_reports/simulation_grid_report_<name>")
  }

  target_dir <- normalizePath(args$dir, mustWork = TRUE)
  outputs <- generate_grid_plots(target_dir)
  message(sprintf(
    "Grid plots written under %s (main heterogeneity plot: %s)",
    outputs$plots_dir,
    basename(outputs$heterogeneity_plot)
  ))
}

main()
