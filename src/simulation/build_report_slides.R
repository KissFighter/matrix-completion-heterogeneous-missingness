#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
script_dir <- local({
  raw_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", raw_args[grepl(file_arg, raw_args)])
  if (length(file_path) > 0L) {
    dirname(normalizePath(file_path[1L]))
  } else {
    normalizePath(getwd())
  }
})
repo_root <- dirname(dirname(script_dir))

find_arg_value <- function(args, key, default = NULL) {
  flag <- paste0("--", key)
  idx <- match(flag, args)
  if (is.na(idx) || idx == length(args)) {
    return(default)
  }
  args[[idx + 1L]]
}

ensure_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

escape_tex <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("_", "\\\\_", x)
  x
}

format_num <- function(x) {
  if (is.na(x) || !is.finite(x)) {
    return("--")
  }
  sprintf("%.4f", x)
}

read_required_csv <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Required CSV not found: %s", path))
  }
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

metric_column <- function(df, preferred, fallback) {
  if (preferred %in% names(df)) {
    return(preferred)
  }
  if (fallback %in% names(df)) {
    return(fallback)
  }
  stop(sprintf("Missing both '%s' and '%s' in aggregated table.", preferred, fallback))
}

build_result_rows <- function(aggregated_df, n_value) {
  rows <- aggregated_df[
    aggregated_df$truth_case == "heterogeneous" &
      aggregated_df$n == n_value &
      aggregated_df$algorithm %in% c("homo", "hetero_oracleP"),
    ,
    drop = FALSE
  ]

  if (!nrow(rows)) {
    return(rows)
  }

  rows[match(c("homo", "hetero_oracleP"), rows$algorithm), , drop = FALSE]
}

large_dir <- normalizePath(
  find_arg_value(
    args,
    "large_dir",
    file.path(repo_root, "results", "simulation", "summaries", "simulation_report_large")
  ),
  mustWork = FALSE
)
mega_dir <- normalizePath(
  find_arg_value(
    args,
    "mega_dir",
    file.path(
      repo_root,
      "results",
      "simulation",
      "summaries",
      "simulation_report_mega_5k_iter300_mc50k"
    )
  ),
  mustWork = FALSE
)
output_dir <- normalizePath(
  find_arg_value(
    args,
    "output_dir",
    file.path(repo_root, "results", "simulation", "summaries", "simulation_report")
  ),
  mustWork = FALSE
)
output_path <- file.path(output_dir, "slides_2pages.tex")

large_agg <- read_required_csv(file.path(large_dir, "aggregated_metrics.csv"))
mega_agg <- if (file.exists(file.path(mega_dir, "aggregated_metrics.csv"))) {
  utils::read.csv(file.path(mega_dir, "aggregated_metrics.csv"), stringsAsFactors = FALSE, check.names = FALSE)
} else {
  NULL
}

full_col <- metric_column(large_agg, "mean_full_rmse_mc", "mean_full_rmse")
missing_col <- metric_column(large_agg, "mean_missing_rmse_mc", "mean_missing_rmse")
low_col <- metric_column(large_agg, "mean_low_prob_rmse_mc", "mean_low_prob_rmse")
elapsed_col <- metric_column(large_agg, "mean_elapsed_seconds", "mean_elapsed_seconds")

large_rows <- build_result_rows(large_agg, 320L)
if (nrow(large_rows) != 2L) {
  stop("Could not find both homo and hetero_oracleP rows for n=320 heterogeneous truth in report_large.")
}

mega_lines <- character(0L)
if (!is.null(mega_agg)) {
  mega_full_col <- metric_column(mega_agg, "mean_full_rmse_mc", "mean_full_rmse")
  mega_missing_col <- metric_column(mega_agg, "mean_missing_rmse_mc", "mean_missing_rmse")
  mega_low_col <- metric_column(mega_agg, "mean_low_prob_rmse_mc", "mean_low_prob_rmse")
  mega_elapsed_col <- metric_column(mega_agg, "mean_elapsed_seconds", "mean_elapsed_seconds")
  mega_rows <- build_result_rows(mega_agg, 5000L)

  if (nrow(mega_rows) == 2L) {
    mega_lines <- c(
      "\\vspace{0.5em}",
      "\\textbf{Optional mega slice ($n=5000$, heterogeneous truth):}\\\\",
      "\\begin{tabular}{lccccc}",
      "$n$ & Algorithm & Full RMSE & Missing RMSE & Low-prob RMSE & Elapsed (s) \\\\",
      "\\hline",
      vapply(seq_len(nrow(mega_rows)), function(idx) {
        row <- mega_rows[idx, , drop = FALSE]
        sprintf(
          "5000 & %s & %s & %s & %s & %s \\\\",
          escape_tex(row$algorithm[[1L]]),
          format_num(row[[mega_full_col]][[1L]]),
          format_num(row[[mega_missing_col]][[1L]]),
          format_num(row[[mega_low_col]][[1L]]),
          format_num(row[[mega_elapsed_col]][[1L]])
        )
      }, character(1L)),
      "\\end{tabular}"
    )
  }
}

slide_lines <- c(
  "\\begin{frame}{Design}",
  "\\small",
  "\\begin{itemize}",
  "\\item Truth matrix: two\\_block\\_advantage, rank $r=2$.",
  "\\item Missingness:",
  "\\begin{itemize}",
  "\\item homogeneous: $p=0.5$",
  "\\item heterogeneous: $k=2$, diag $=0.90$, off $=0.10$",
  "\\end{itemize}",
  "\\item Observations: $A_{ij} \\sim \\mathrm{Bernoulli}(P_{ij})$, $Y = A \\odot M_{\\mathrm{true}}$.",
  "\\item Algorithms: \\texttt{homo}, \\texttt{hetero\\_oracleP}.",
  "\\item Metrics (Monte Carlo): \\texttt{full\\_rmse\\_mc}, \\texttt{missing\\_rmse\\_mc}, \\texttt{low\\_prob\\_rmse\\_mc}.",
  "\\end{itemize}",
  "\\end{frame}",
  "",
  "\\begin{frame}{Results}",
  "\\small",
  "\\textbf{Large experiment slice: heterogeneous truth, $n=320$.}\\\\",
  "\\begin{tabular}{lccccc}",
  "Algorithm & Full RMSE & Missing RMSE & Low-prob RMSE & Elapsed (s) \\\\",
  "\\hline",
  vapply(seq_len(nrow(large_rows)), function(idx) {
    row <- large_rows[idx, , drop = FALSE]
    sprintf(
      "%s & %s & %s & %s & %s \\\\",
      escape_tex(row$algorithm[[1L]]),
      format_num(row[[full_col]][[1L]]),
      format_num(row[[missing_col]][[1L]]),
      format_num(row[[low_col]][[1L]]),
      format_num(row[[elapsed_col]][[1L]])
    )
  }, character(1L)),
  "\\end{tabular}",
  mega_lines,
  "\\vspace{0.5em}",
  "Under heterogeneous missingness, hetero\\_oracleP reduces error especially on low-probability (hard-to-observe) entries.",
  "\\end{frame}"
)

ensure_dir(output_dir)
writeLines(slide_lines, con = output_path, useBytes = TRUE)
message(sprintf("Wrote %s", output_path))
