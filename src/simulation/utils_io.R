ensure_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

timestamp_tag <- function() {
  format(Sys.time(), "%Y%m%d_%H%M%S")
}

sanitize_output_name <- function(x) {
  gsub("[^A-Za-z0-9_-]+", "_", x)
}

build_results_root <- function(repo_root, config) {
  suffix <- if (!is.null(config$output_name) && nzchar(config$output_name)) {
    sanitize_output_name(config$output_name)
  } else {
    timestamp_tag()
  }

  if (identical(config$mode, "grid")) {
    path <- file.path(
      repo_root,
      "results",
      "simulation",
      "grid_reports",
      sprintf("simulation_grid_report_%s", suffix)
    )
  } else {
    path <- file.path(
      repo_root,
      "results",
      "simulation",
      "summaries",
      sprintf("simulation_%s", suffix)
    )
  }

  ensure_dir(path)
}

build_run_id <- function(run_spec, matrix_case) {
  if (identical(run_spec$truth_case[[1L]], "homogeneous")) {
    return(sprintf(
      "matrix=%s_truth=%s_alg=%s_n=%d_seed=%d_p=%.2f",
      matrix_case,
      run_spec$truth_case[[1L]],
      run_spec$algorithm[[1L]],
      run_spec$n[[1L]],
      run_spec$seed[[1L]],
      run_spec$p[[1L]]
    ))
  }

  sprintf(
    "matrix=%s_truth=%s_alg=%s_n=%d_seed=%d_k=%d_B=%s_diag=%.2f_off=%.2f",
    matrix_case,
    run_spec$truth_case[[1L]],
    run_spec$algorithm[[1L]],
    run_spec$n[[1L]],
    run_spec$seed[[1L]],
    run_spec$k[[1L]],
    run_spec$B_mode[[1L]],
    run_spec$diag[[1L]],
    run_spec$off[[1L]]
  )
}

json_escape <- function(x) {
  x <- gsub("\\\\", "\\\\\\\\", x)
  x <- gsub("\"", "\\\\\"", x)
  x <- gsub("\n", "\\\\n", x)
  x
}

json_scalar <- function(x) {
  if (is.null(x) || length(x) == 0L || anyNA(x)) {
    return("null")
  }

  if (is.logical(x)) {
    return(tolower(as.character(x)))
  }

  if (is.numeric(x)) {
    return(format(x, digits = 15L, scientific = FALSE, trim = TRUE))
  }

  sprintf("\"%s\"", json_escape(as.character(x)))
}

to_json_text <- function(x, indent = 0L) {
  spacer <- paste(rep.int(" ", indent), collapse = "")
  child_indent <- indent + 2L
  child_spacer <- paste(rep.int(" ", child_indent), collapse = "")

  if (is.list(x)) {
    nm <- names(x)
    if (is.null(nm)) {
      items <- vapply(x, to_json_text, character(1L), indent = child_indent)
      return(sprintf("[%s]", paste(items, collapse = ", ")))
    }

    entries <- vapply(seq_along(x), function(idx) {
      sprintf(
        "%s\"%s\": %s",
        child_spacer,
        json_escape(nm[[idx]]),
        to_json_text(x[[idx]], indent = child_indent)
      )
    }, character(1L))

    return(sprintf("{\n%s\n%s}", paste(entries, collapse = ",\n"), spacer))
  }

  if (length(x) > 1L) {
    items <- vapply(seq_along(x), function(idx) json_scalar(x[[idx]]), character(1L))
    return(sprintf("[%s]", paste(items, collapse = ", ")))
  }

  json_scalar(x)
}

write_json_file <- function(x, path) {
  writeLines(to_json_text(x), con = path, useBytes = TRUE)
}

write_lines_file <- function(lines, path) {
  writeLines(lines, con = path, useBytes = TRUE)
}

default_metric_columns <- function() {
  c(
    "full_rmse",
    "missing_rmse",
    "low_prob_rmse",
    "observed_rmse",
    "full_rmse_mc",
    "missing_rmse_mc",
    "low_prob_rmse_mc",
    "observed_rmse_mc",
    "elapsed_seconds",
    "final_loss"
  )
}

# Unified heterogeneity metric for block model missingness.
# - diag_minus_off: special case for diag/off parameterization
# - sd_B / sd_P: extension hooks for general P = Z B Z^T
compute_heterogeneity_level <- function(B, Z = NULL, method = c("diag_minus_off", "sd_B", "sd_P")) {
  method <- match.arg(method)

  if (is.null(B) || !is.matrix(B) || !length(B)) {
    return(NA_real_)
  }

  if (identical(method, "diag_minus_off")) {
    if (nrow(B) != ncol(B)) {
      return(NA_real_)
    }
    off_values <- B[row(B) != col(B)]
    if (!length(off_values)) {
      return(NA_real_)
    }
    return(as.numeric(mean(diag(B)) - mean(off_values)))
  }

  if (identical(method, "sd_B")) {
    return(as.numeric(stats::sd(as.vector(B))))
  }

  if (is.null(Z) || !is.matrix(Z) || !length(Z)) {
    return(NA_real_)
  }
  P <- Z %*% B %*% t(Z)
  as.numeric(stats::sd(as.vector(P)))
}

# Record-level helper used by result tables and plotting code.
# Keeps current grid behavior stable: diag_off + k=2 uses diag-off directly.
compute_heterogeneity_level_from_record <- function(diag = NA_real_,
                                                    off = NA_real_,
                                                    k = NA_integer_,
                                                    B_mode = NA_character_,
                                                    B = NULL,
                                                    Z = NULL,
                                                    fallback_method = c("na", "sd_B", "sd_P")) {
  fallback_method <- match.arg(fallback_method)

  if (identical(B_mode, "diag_off") &&
      is.finite(k) &&
      as.integer(k) == 2L &&
      is.finite(diag) &&
      is.finite(off)) {
    return(as.numeric(diag - off))
  }

  if (!is.null(B) && is.matrix(B)) {
    if (identical(fallback_method, "sd_B")) {
      return(compute_heterogeneity_level(B = B, method = "sd_B"))
    }
    if (identical(fallback_method, "sd_P")) {
      return(compute_heterogeneity_level(B = B, Z = Z, method = "sd_P"))
    }
  }

  NA_real_
}

ensure_heterogeneity_level_column <- function(df) {
  if ("heterogeneity_level" %in% names(df)) {
    return(df)
  }

  df$heterogeneity_level <- NA_real_
  required_cols <- c("diag", "off", "k", "B_mode")
  if (!all(required_cols %in% names(df))) {
    return(df)
  }

  df$heterogeneity_level <- vapply(seq_len(nrow(df)), function(idx) {
    compute_heterogeneity_level_from_record(
      diag = df$diag[[idx]],
      off = df$off[[idx]],
      k = df$k[[idx]],
      B_mode = df$B_mode[[idx]],
      fallback_method = "na"
    )
  }, numeric(1L))
  df
}

aggregate_metric_table_generic <- function(summary_df, group_cols, metric_cols = default_metric_columns()) {
  if (!nrow(summary_df)) {
    return(summary_df)
  }

  split_inputs <- lapply(group_cols, function(col) {
    values <- summary_df[[col]]
    if (is.numeric(values)) {
      values_chr <- ifelse(is.na(values), "__NA__", format(values, digits = 15L, scientific = FALSE, trim = TRUE))
      return(values_chr)
    }

    values_chr <- as.character(values)
    values_chr[is.na(values_chr)] <- "__NA__"
    values_chr
  })

  grouping <- do.call(interaction, c(split_inputs, list(drop = TRUE, lex.order = TRUE)))
  splits <- split(summary_df, grouping)

  aggregated_rows <- lapply(splits, function(chunk) {
    row <- list()
    for (col in group_cols) {
      row[[col]] <- chunk[[col]][[1L]]
    }
    row$runs <- nrow(chunk)

    for (metric in metric_cols) {
      values <- chunk[[metric]]
      row[[paste0("mean_", metric)]] <- mean(values, na.rm = TRUE)
      row[[paste0("sd_", metric)]] <- stats::sd(values, na.rm = TRUE)
    }

    data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
  })

  aggregated <- do.call(rbind, aggregated_rows)
  rownames(aggregated) <- NULL
  ordering <- do.call(order, c(lapply(group_cols, function(col) aggregated[[col]]), list(na.last = TRUE)))
  aggregated[ordering, , drop = FALSE]
}

aggregate_metric_table <- function(summary_df) {
  if (!nrow(summary_df)) {
    return(summary_df)
  }

  aggregate_metric_table_generic(
    summary_df = summary_df,
    group_cols = c("n", "truth_case", "algorithm")
  )
}

aggregate_grid_metric_table <- function(summary_df) {
  if (!nrow(summary_df)) {
    return(summary_df)
  }

  aggregate_metric_table_generic(
    summary_df = summary_df,
    group_cols = c(
      "n", "truth_case", "p", "k", "diag", "off", "heterogeneity_level", "B_mode", "B_jitter",
      "low_prob_definition", "q_low", "algorithm", "sweep_type", "sweep_value"
    )
  )
}

plot_algorithm_colors <- function() {
  c(
    homo = "#1b6ca8",
    hetero_oracleP = "#d95f02"
  )
}

plot_grid_panel <- function(df, facet_values, x_col, y_col, sd_col, output_path,
                            xlab, ylab, title_text) {
  colors <- plot_algorithm_colors()
  algorithms <- intersect(names(colors), unique(df$algorithm))

  grDevices::png(filename = output_path, width = 1800, height = 800, res = 160)
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit({
    graphics::par(old_par)
    grDevices::dev.off()
  }, add = TRUE)

  graphics::par(mfrow = c(1, length(facet_values)), mar = c(4.5, 4.8, 3.8, 1.2), oma = c(0, 0, 2, 0))

  for (facet_value in facet_values) {
    panel_df <- df[df$n == facet_value, , drop = FALSE]
    x_range <- range(panel_df[[x_col]], na.rm = TRUE)
    y_lower <- panel_df[[y_col]] - ifelse(is.na(panel_df[[sd_col]]), 0, panel_df[[sd_col]])
    y_upper <- panel_df[[y_col]] + ifelse(is.na(panel_df[[sd_col]]), 0, panel_df[[sd_col]])
    y_range <- range(c(y_lower, y_upper), na.rm = TRUE)

    graphics::plot(
      x_range,
      y_range,
      type = "n",
      xlab = xlab,
      ylab = ylab,
      main = sprintf("n = %d", facet_value)
    )
    graphics::grid(col = "grey90")

    for (algorithm in algorithms) {
      algorithm_df <- panel_df[panel_df$algorithm == algorithm, , drop = FALSE]
      algorithm_df <- algorithm_df[order(algorithm_df[[x_col]]), , drop = FALSE]
      x_vals <- algorithm_df[[x_col]]
      y_vals <- algorithm_df[[y_col]]
      sd_vals <- algorithm_df[[sd_col]]

      graphics::lines(x_vals, y_vals, col = colors[[algorithm]], lwd = 2)
      graphics::points(x_vals, y_vals, col = colors[[algorithm]], pch = 19, cex = 1.1)

      if (any(is.finite(sd_vals))) {
        finite_idx <- is.finite(sd_vals)
        graphics::arrows(
          x0 = x_vals[finite_idx],
          y0 = y_vals[finite_idx] - sd_vals[finite_idx],
          x1 = x_vals[finite_idx],
          y1 = y_vals[finite_idx] + sd_vals[finite_idx],
          angle = 90,
          code = 3,
          length = 0.04,
          col = colors[[algorithm]],
          lwd = 1.2
        )
      }
    }

    graphics::legend(
      "topright",
      legend = algorithms,
      col = colors[algorithms],
      lty = 1,
      lwd = 2,
      pch = 19,
      bty = "n",
      cex = 0.9
    )
  }

  graphics::mtext(title_text, outer = TRUE, cex = 1.2, font = 2, line = 0.5)
}

plot_heterogeneity_level_panel <- function(df, output_path) {
  if (!nrow(df)) {
    return(invisible(NULL))
  }

  plot_grid_panel(
    df = df,
    facet_values = sort(unique(df$n)),
    x_col = "heterogeneity_level",
    y_col = "mean_low_prob_rmse_mc",
    sd_col = "sd_low_prob_rmse_mc",
    output_path = output_path,
    xlab = "Heterogeneity level (diag - off)",
    ylab = "Mean low_prob_rmse_mc",
    title_text = "Heterogeneous truth (k=2, B_mode=diag_off): low-probability RMSE vs heterogeneity level"
  )
}

plot_hetero_grid_panel <- function(df, output_path) {
  colors <- plot_algorithm_colors()
  lty_map <- c(diag_off = 1, random_sym = 2, other = 3)
  n_values <- sort(unique(df$n))
  k_values <- sort(unique(df$k))

  grDevices::png(filename = output_path, width = 1800, height = 1000, res = 160)
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit({
    graphics::par(old_par)
    grDevices::dev.off()
  }, add = TRUE)

  graphics::par(
    mfrow = c(length(k_values), length(n_values)),
    mar = c(4.2, 4.6, 2.8, 1.0),
    oma = c(0, 0, 3, 0)
  )

  for (k_value in k_values) {
    for (n_value in n_values) {
      panel_df <- df[df$n == n_value & df$k == k_value, , drop = FALSE]
      if (!nrow(panel_df)) {
        graphics::plot.new()
        next
      }

      x_range <- range(panel_df$off, na.rm = TRUE)
      y_lower <- panel_df$mean_low_prob_rmse_mc - ifelse(is.na(panel_df$sd_low_prob_rmse_mc), 0, panel_df$sd_low_prob_rmse_mc)
      y_upper <- panel_df$mean_low_prob_rmse_mc + ifelse(is.na(panel_df$sd_low_prob_rmse_mc), 0, panel_df$sd_low_prob_rmse_mc)
      y_range <- range(c(y_lower, y_upper), na.rm = TRUE)

      graphics::plot(
        x_range,
        y_range,
        type = "n",
        xlab = "off",
        ylab = "Mean low_prob_rmse_mc",
        main = sprintf("k = %d, n = %d", k_value, n_value)
      )
      graphics::grid(col = "grey90")

      combos <- unique(panel_df[, c("algorithm", "B_mode"), drop = FALSE])
      combos <- combos[order(combos$algorithm, combos$B_mode), , drop = FALSE]

      for (idx in seq_len(nrow(combos))) {
        algorithm <- combos$algorithm[[idx]]
        B_mode <- combos$B_mode[[idx]]
        subset_df <- panel_df[panel_df$algorithm == algorithm & panel_df$B_mode == B_mode, , drop = FALSE]
        subset_df <- subset_df[order(subset_df$off), , drop = FALSE]
        x_vals <- subset_df$off
        y_vals <- subset_df$mean_low_prob_rmse_mc
        sd_vals <- subset_df$sd_low_prob_rmse_mc
        line_type <- if (B_mode %in% names(lty_map)) lty_map[[B_mode]] else lty_map[["other"]]

        graphics::lines(x_vals, y_vals, col = colors[[algorithm]], lwd = 2, lty = line_type)
        graphics::points(x_vals, y_vals, col = colors[[algorithm]], pch = 19, cex = 1.0)

        if (any(is.finite(sd_vals) & sd_vals > 0)) {
          finite_idx <- is.finite(sd_vals) & sd_vals > 0
          graphics::arrows(
            x0 = x_vals[finite_idx],
            y0 = y_vals[finite_idx] - sd_vals[finite_idx],
            x1 = x_vals[finite_idx],
            y1 = y_vals[finite_idx] + sd_vals[finite_idx],
            angle = 90,
            code = 3,
            length = 0.04,
            col = colors[[algorithm]],
            lwd = 1
          )
        }
      }

      graphics::legend(
        "topright",
        legend = c("homo", "hetero_oracleP", "diag_off", "random_sym"),
        col = c(colors[["homo"]], colors[["hetero_oracleP"]], "black", "black"),
        lty = c(1, 1, lty_map[["diag_off"]], lty_map[["random_sym"]]),
        lwd = c(2, 2, 2, 2),
        pch = c(19, 19, NA, NA),
        bty = "n",
        cex = 0.82
      )
    }
  }

  graphics::mtext(
    "Heterogeneous truth: low-probability RMSE vs off under P = Z B Z^T",
    outer = TRUE,
    cex = 1.25,
    font = 2,
    line = 1
  )
}

build_gap_summary <- function(aggregated_df, truth_case, value_col, metric_col) {
  subset_df <- aggregated_df[aggregated_df$truth_case == truth_case, , drop = FALSE]
  if (!nrow(subset_df)) {
    return(NULL)
  }

  merge_cols <- c("n", value_col)
  if ("k" %in% names(subset_df) && any(is.finite(subset_df$k))) {
    merge_cols <- c(merge_cols, "k")
  }
  if ("B_mode" %in% names(subset_df) && any(!is.na(subset_df$B_mode))) {
    merge_cols <- c(merge_cols, "B_mode")
  }

  homo_df <- subset_df[subset_df$algorithm == "homo", c(merge_cols, metric_col), drop = FALSE]
  hetero_df <- subset_df[subset_df$algorithm == "hetero_oracleP", c(merge_cols, metric_col), drop = FALSE]
  merged <- merge(
    homo_df,
    hetero_df,
    by = merge_cols,
    suffixes = c("_homo", "_hetero")
  )

  if (!nrow(merged)) {
    return(NULL)
  }

  merged$gap <- merged[[paste0(metric_col, "_homo")]] - merged[[paste0(metric_col, "_hetero")]]
  merged
}

generate_grid_plots <- function(result_dir) {
  aggregated_path <- file.path(result_dir, "grid_aggregated.csv")
  if (!file.exists(aggregated_path)) {
    stop(sprintf("grid_aggregated.csv not found in %s", result_dir))
  }

  aggregated_df <- utils::read.csv(aggregated_path, stringsAsFactors = FALSE, check.names = FALSE)
  aggregated_df <- ensure_heterogeneity_level_column(aggregated_df)
  plots_dir <- ensure_dir(file.path(result_dir, "plots"))
  algorithm_levels <- names(plot_algorithm_colors())

  hetero_df <- aggregated_df[
    aggregated_df$truth_case == "heterogeneous" &
      is.finite(aggregated_df$off) &
      is.finite(aggregated_df$mean_low_prob_rmse_mc) &
      is.finite(aggregated_df$k),
    ,
    drop = FALSE
  ]
  hetero_main_df <- aggregated_df[
    aggregated_df$truth_case == "heterogeneous" &
      !is.na(aggregated_df$B_mode) &
      aggregated_df$B_mode == "diag_off" &
      is.finite(aggregated_df$k) &
      aggregated_df$k == 2 &
      is.finite(aggregated_df$heterogeneity_level) &
      is.finite(aggregated_df$mean_low_prob_rmse_mc) &
      aggregated_df$algorithm %in% algorithm_levels,
    ,
    drop = FALSE
  ]
  homo_df <- aggregated_df[
    aggregated_df$truth_case == "homogeneous" &
      is.finite(aggregated_df$p) &
      is.finite(aggregated_df$mean_missing_rmse_mc),
    ,
    drop = FALSE
  ]

  if (nrow(hetero_df)) {
    plot_hetero_grid_panel(
      df = hetero_df,
      output_path = file.path(plots_dir, "hetero_off_sweep_lowprob_rmse.png")
    )
  }
  if (nrow(hetero_main_df)) {
    plot_heterogeneity_level_panel(
      df = hetero_main_df,
      output_path = file.path(plots_dir, "heterogeneity_level_lowprob_rmse.png")
    )
  }

  if (nrow(homo_df)) {
    plot_grid_panel(
      df = homo_df,
      facet_values = sort(unique(homo_df$n)),
      x_col = "p",
      y_col = "mean_missing_rmse_mc",
      sd_col = "sd_missing_rmse_mc",
      output_path = file.path(plots_dir, "homo_p_sweep_missing_rmse.png"),
      xlab = "p",
      ylab = "Mean missing_rmse_mc",
      title_text = "Homogeneous truth: missing RMSE vs p"
    )
  }

  hetero_gap <- build_gap_summary(
    aggregated_df = hetero_main_df,
    truth_case = "heterogeneous",
    value_col = "heterogeneity_level",
    metric_col = "mean_low_prob_rmse_mc"
  )
  homo_gap <- build_gap_summary(
    aggregated_df = aggregated_df,
    truth_case = "homogeneous",
    value_col = "p",
    metric_col = "mean_missing_rmse_mc"
  )

  summary_lines <- character(0L)
  if (!is.null(hetero_gap)) {
    hetero_gap <- hetero_gap[order(hetero_gap$n, hetero_gap$heterogeneity_level), , drop = FALSE]
    summary_lines <- c(
      summary_lines,
      sprintf(
        "hetero truth (k=2, diag_off): mean low-prob RMSE gap over heterogeneity level (homo - hetero_oracleP) ranges from %.4f to %.4f.",
        min(hetero_gap$gap, na.rm = TRUE),
        max(hetero_gap$gap, na.rm = TRUE)
      )
    )
  }

  if (!is.null(homo_gap)) {
    summary_lines <- c(
      summary_lines,
      sprintf(
        "homo truth: mean missing RMSE gap (homo - hetero_oracleP) ranges from %.4f to %.4f.",
        min(homo_gap$gap, na.rm = TRUE),
        max(homo_gap$gap, na.rm = TRUE)
      )
    )
  }

  if (length(summary_lines)) {
    message(paste(summary_lines, collapse = "\n"))
  }

  invisible(list(
    plots_dir = plots_dir,
    hetero_plot = file.path(plots_dir, "hetero_off_sweep_lowprob_rmse.png"),
    heterogeneity_plot = file.path(plots_dir, "heterogeneity_level_lowprob_rmse.png"),
    homo_plot = file.path(plots_dir, "homo_p_sweep_missing_rmse.png")
  ))
}

format_slide_number <- function(x) {
  if (is.na(x) || !is.finite(x)) {
    return("--")
  }

  sprintf("%.4f", x)
}

latex_escape <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("_", "\\\\_", x)
  x
}

select_slide_rows <- function(summary_df, aggregated_df) {
  target_n <- 320L

  if (nrow(aggregated_df)) {
    rows <- aggregated_df[
      aggregated_df$n == target_n & aggregated_df$truth_case == "heterogeneous",
      ,
      drop = FALSE
    ]
    if (nrow(rows)) {
      return(list(type = "aggregated", data = rows))
    }
  }

  rows <- summary_df[
    summary_df$n == target_n & summary_df$truth_case == "heterogeneous",
    ,
    drop = FALSE
  ]
  if (nrow(rows)) {
    return(list(type = "summary", data = rows))
  }

  fallback <- summary_df[summary_df$truth_case == "heterogeneous", , drop = FALSE]
  if (!nrow(fallback)) {
    return(list(type = "none", data = fallback))
  }

  fallback_n <- min(fallback$n)
  fallback <- fallback[fallback$n == fallback_n, , drop = FALSE]
  list(type = "summary", data = fallback)
}

generate_slides_2pages <- function(result_root, summary_df, aggregated_df, config) {
  selected <- select_slide_rows(summary_df = summary_df, aggregated_df = aggregated_df)
  slide_rows <- selected$data

  if (selected$type == "aggregated") {
    metric_full <- "mean_full_rmse"
    metric_missing <- "mean_missing_rmse"
    metric_low <- "mean_low_prob_rmse"
    metric_note <- if (nrow(slide_rows) && all(slide_rows$runs > 1L, na.rm = TRUE)) {
      "Table reports mean Monte Carlo RMSE across seeds."
    } else {
      "Table reports Monte Carlo RMSE from one run."
    }
  } else {
    metric_full <- "full_rmse"
    metric_missing <- "missing_rmse"
    metric_low <- "low_prob_rmse"
    metric_note <- "Table reports Monte Carlo RMSE from one run."
  }

  if (nrow(slide_rows)) {
    slide_rows <- slide_rows[match(config$algorithms, slide_rows$algorithm), , drop = FALSE]
    slide_rows <- slide_rows[!is.na(slide_rows$algorithm), , drop = FALSE]
  }

  table_lines <- if (!nrow(slide_rows)) {
    c("No heterogeneous-truth rows found.")
  } else {
    c(
      "\\begin{tabular}{lccc}",
      "Algorithm & Full RMSE & Missing RMSE & Low-prob RMSE \\\\",
      "\\hline",
      vapply(seq_len(nrow(slide_rows)), function(idx) {
        row <- slide_rows[idx, , drop = FALSE]
        sprintf(
          "%s & %s & %s & %s \\\\",
          latex_escape(row$algorithm[[1L]]),
          format_slide_number(row[[metric_full]][[1L]]),
          format_slide_number(row[[metric_missing]][[1L]]),
          format_slide_number(row[[metric_low]][[1L]])
        )
      }, character(1L)),
      "\\end{tabular}"
    )
  }

  lines <- c(
    "\\begin{frame}{Simulation Design}",
    "\\small",
    "\\begin{itemize}",
    "\\item Matrix case: two-block advantage with $s_i \\in \\{+1,-1\\}$ and $X=[\\mathbf{1}, s]$.",
    sprintf(
      "\\item Truth matrix: $M^*=X\\,\\mathrm{diag}(%.2f, %.2f)\\,X^\\top + E$, with $E_{ij}\\sim N(0, %.1e)$.",
      config$base_level,
      config$contrast,
      config$sigma
    ),
    sprintf(
      "\\item Homogeneous mask: $P_{ij}=%.2f$. Heterogeneous mask: $P_{ij}=%.2f$ within block and $P_{ij}=%.2f$ off block.",
      config$p_homo,
      config$diag,
      config$off
    ),
    sprintf(
      "\\item Baselines: homogeneous GD uses $L=\\frac{1}{2p}\\|A\\odot(\\hat M-Y)\\|_F^2$; heterogeneous GD uses oracle $P$ and $L=\\frac12\\|(P^{-1/2})\\odot A\\odot(\\hat M-Y)\\|_F^2$."
    ),
    sprintf(
      "\\item Large-$n$ evaluation uses Monte Carlo RMSE with %d/%d/%d samples for full/missing/low-prob entries.",
      config$mc_samples_full,
      config$mc_samples_missing,
      config$mc_samples_low
    ),
    "\\end{itemize}",
    "\\end{frame}",
    "",
    "\\begin{frame}{Results Table}",
    "\\small",
    sprintf(
      "\\textbf{Target slice:} $n=320$, heterogeneous missingness, matrix case = %s.\\\\",
      latex_escape(config$matrix_case)
    ),
    table_lines,
    "\\vspace{0.5em}",
    sprintf("\\footnotesize %s", metric_note),
    "\\end{frame}"
  )

  write_lines_file(lines, file.path(result_root, "slides_2pages.tex"))
}
