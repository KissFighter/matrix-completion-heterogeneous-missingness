#!/usr/bin/env Rscript

script_dir <- synthetic2_script_dir <- local({
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", args[grepl(file_arg, args)])
  if (length(file_path) > 0L) {
    dirname(normalizePath(file_path[1L]))
  } else {
    normalizePath(getwd())
  }
})

source(file.path(script_dir, "config.R"))
source(file.path(script_dir, "generate_truth.R"))
source(file.path(script_dir, "algorithms.R"))
source(file.path(script_dir, "metrics.R"))
source(file.path(script_dir, "generate_mask.R"))
source(file.path(script_dir, "utils_io.R"))

run_single_experiment <- function(run_spec, config, result_root) {
  run_id <- build_run_id(
    run_spec = run_spec,
    matrix_case = config$matrix_case
  )
  run_dir <- ensure_dir(file.path(result_root, "runs", run_id))

  message(sprintf(
    "[simulation] run=%s n=%d truth=%s algorithm=%s seed=%d",
    run_id,
    run_spec$n,
    run_spec$truth_case,
    run_spec$algorithm,
    run_spec$seed
  ))

  set.seed(run_spec$seed)
  truth <- generate_truth_matrix(
    matrix_case = config$matrix_case,
    n = run_spec$n,
    r = config$r,
    sigma = config$sigma,
    base_level = config$base_level,
    contrast = config$contrast,
    symmetric = config$symmetric
  )
  block <- if (!is.null(truth$block)) truth$block else build_two_block_groups(run_spec$n)
  run_p <- if ("p" %in% names(run_spec)) run_spec$p[[1L]] else config$p_homo
  run_diag <- if ("diag" %in% names(run_spec)) run_spec$diag[[1L]] else config$diag
  run_off <- if ("off" %in% names(run_spec)) run_spec$off[[1L]] else config$off
  run_k <- if ("k" %in% names(run_spec) && !is.na(run_spec$k[[1L]])) run_spec$k[[1L]] else config$k
  run_B_mode <- if ("B_mode" %in% names(run_spec) && !is.na(run_spec$B_mode[[1L]])) run_spec$B_mode[[1L]] else config$B_mode
  run_B_jitter <- if ("B_jitter" %in% names(run_spec) && !is.na(run_spec$B_jitter[[1L]])) run_spec$B_jitter[[1L]] else config$B_jitter
  run_B_seed <- if ("B_seed" %in% names(run_spec) && !is.na(run_spec$B_seed[[1L]])) run_spec$B_seed[[1L]] else NA_integer_
  run_q_low <- if ("q_low" %in% names(run_spec) && !is.na(run_spec$q_low[[1L]])) run_spec$q_low[[1L]] else config$q_low
  missingness_spec <- build_missingness_spec(
    truth_case = run_spec$truth_case,
    n = run_spec$n,
    p_homo = run_p,
    diag_prob = run_diag,
    off_prob = run_off,
    pmin = config$pmin,
    block = block,
    k = run_k,
    B_mode = run_B_mode,
    B_jitter = run_B_jitter,
    B_seed = run_B_seed,
    q_low = run_q_low
  )
  heterogeneity_level <- if (identical(run_spec$truth_case[[1L]], "heterogeneous")) {
    compute_heterogeneity_level_from_record(
      diag = missingness_spec$diag,
      off = missingness_spec$off,
      k = missingness_spec$k,
      B_mode = missingness_spec$B_mode,
      B = missingness_spec$B,
      fallback_method = "na"
    )
  } else {
    NA_real_
  }
  A <- sample_mask_from_spec(missingness_spec)
  Y_obs <- observe_matrix(truth$M_true, A)

  experiment_start <- proc.time()[["elapsed"]]
  fit <- fit_weighted_gd(
    Y_obs = Y_obs,
    A = A,
    algorithm = run_spec$algorithm,
    missingness_spec = missingness_spec,
    config = config,
    rng_seed = run_spec$seed + 1000L
  )
  elapsed_seconds <- proc.time()[["elapsed"]] - experiment_start

  metrics_row <- metrics_mc(
    M_true = truth$M_true,
    U = fit$U,
    V = fit$V,
    A = A,
    missingness_spec = missingness_spec,
    sample_full = config$mc_samples_full,
    sample_missing = config$mc_samples_missing,
    sample_low = config$mc_samples_low,
    sample_observed = config$mc_samples_observed
  )
  within_block_rmse_mc <- if (identical(run_spec$truth_case[[1L]], "heterogeneous")) {
    pair_rmse(
      M_true = truth$M_true,
      U = fit$U,
      V = fit$V,
      pairs = sample_within_block_pairs(
        spec = missingness_spec,
        size = config$mc_samples_low
      )
    )
  } else {
    NA_real_
  }
  between_block_rmse_mc <- if (identical(run_spec$truth_case[[1L]], "heterogeneous")) {
    pair_rmse(
      M_true = truth$M_true,
      U = fit$U,
      V = fit$V,
      pairs = sample_between_block_pairs(
        spec = missingness_spec,
        size = config$mc_samples_low
      )
    )
  } else {
    NA_real_
  }

  summary_row <- cbind(
    data.frame(
      run_id = run_id,
      mode = config$mode,
      matrix_case = config$matrix_case,
      n = run_spec$n,
      seed = run_spec$seed,
      truth_case = run_spec$truth_case,
      algorithm = run_spec$algorithm,
      p = if (identical(run_spec$truth_case[[1L]], "homogeneous")) missingness_spec$p else NA_real_,
      k = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$k else NA_integer_,
      diag = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$diag else NA_real_,
      off = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$off else NA_real_,
      heterogeneity_level = heterogeneity_level,
      B_mode = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_mode else NA_character_,
      B_jitter = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_jitter else NA_real_,
      B_seed = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_seed else NA_integer_,
      sweep_type = if ("sweep_type" %in% names(run_spec)) run_spec$sweep_type[[1L]] else "default",
      sweep_value = if ("sweep_value" %in% names(run_spec)) run_spec$sweep_value[[1L]] else NA_real_,
      low_prob_definition = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$low_prob_definition else NA_character_,
      q_low = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$q_low else NA_real_,
      r = config$r,
      sigma = config$sigma,
      eta = config$eta,
      max_iter = config$max_iter,
      tol = config$tol,
      lambda = config$lambda,
      p_homo = config$p_homo,
      iterations = fit$iterations,
      converged = fit$converged,
      status = fit$status,
      final_loss = fit$final_loss,
      elapsed_seconds = elapsed_seconds,
      stringsAsFactors = FALSE
    ),
    metrics_row,
    data.frame(
      within_block_rmse_mc = within_block_rmse_mc,
      between_block_rmse_mc = between_block_rmse_mc,
      stringsAsFactors = FALSE
    )
  )

  run_config <- list(
    run_id = run_id,
    mode = config$mode,
    matrix_case = config$matrix_case,
    truth_case = run_spec$truth_case,
    algorithm = run_spec$algorithm,
    n = run_spec$n,
    seed = run_spec$seed,
    p = if (identical(run_spec$truth_case[[1L]], "homogeneous")) missingness_spec$p else NA_real_,
    k = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$k else NA_integer_,
    diag = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$diag else NA_real_,
    off = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$off else NA_real_,
    heterogeneity_level = heterogeneity_level,
    B_mode = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_mode else NA_character_,
    B_jitter = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_jitter else NA_real_,
    B_seed = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$B_seed else NA_integer_,
    sweep_type = if ("sweep_type" %in% names(run_spec)) run_spec$sweep_type[[1L]] else "default",
    sweep_value = if ("sweep_value" %in% names(run_spec)) run_spec$sweep_value[[1L]] else NA_real_,
    low_prob_definition = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$low_prob_definition else NA_character_,
    q_low = if (identical(run_spec$truth_case[[1L]], "heterogeneous")) missingness_spec$q_low else NA_real_,
    r = config$r,
    sigma = config$sigma,
    eta = config$eta,
    max_iter = config$max_iter,
    tol = config$tol,
    lambda = config$lambda,
    p_homo = config$p_homo,
    pmin = config$pmin,
    base_level = config$base_level,
    contrast = config$contrast,
    mc_samples = list(
      full = config$mc_samples_full,
      missing = config$mc_samples_missing,
      low = config$mc_samples_low,
      observed = config$mc_samples_observed
    )
  )

  write_json_file(run_config, file.path(run_dir, "config.json"))
  utils::write.csv(summary_row, file = file.path(run_dir, "metrics.csv"), row.names = FALSE)

  if (isTRUE(config$save_loss_history)) {
    if (fit$iterations > 0L) {
      loss_history_df <- data.frame(
        iteration = seq_len(fit$iterations),
        loss = fit$loss_history[seq_len(fit$iterations)],
        eta = fit$eta_history[seq_len(fit$iterations)],
        stringsAsFactors = FALSE
      )
    } else {
      loss_history_df <- data.frame(
        iteration = integer(0L),
        loss = numeric(0L),
        eta = numeric(0L),
        stringsAsFactors = FALSE
      )
    }
    utils::write.csv(loss_history_df, file = file.path(run_dir, "loss_history.csv"), row.names = FALSE)
  }

  log_lines <- c(
    fit$logs,
    sprintf("status=%s", fit$status),
    sprintf("iterations=%d", fit$iterations),
    sprintf("elapsed_seconds=%.6f", elapsed_seconds),
    sprintf("full_rmse=%.6f", summary_row$full_rmse[[1L]]),
    sprintf("missing_rmse=%.6f", summary_row$missing_rmse[[1L]]),
    sprintf("low_prob_rmse=%s", if (is.na(summary_row$low_prob_rmse[[1L]])) "NA" else sprintf("%.6f", summary_row$low_prob_rmse[[1L]]))
  )
  write_lines_file(log_lines, file.path(run_dir, "logs.txt"))

  summary_row
}

main <- function() {
  config <- synthetic2_build_config(commandArgs(trailingOnly = TRUE))
  repo_root <- dirname(dirname(script_dir))
  result_root <- build_results_root(repo_root = repo_root, config = config)
  run_grid <- synthetic2_build_run_grid(config)
  run_grid <- run_grid[order(run_grid$n, run_grid$seed, run_grid$truth_case, run_grid$algorithm), , drop = FALSE]

  summary_rows <- vector("list", nrow(run_grid))

  for (idx in seq_len(nrow(run_grid))) {
    summary_rows[[idx]] <- run_single_experiment(
      run_spec = run_grid[idx, , drop = FALSE],
      config = config,
      result_root = result_root
    )
  }

  summary_df <- do.call(rbind, summary_rows)
  rownames(summary_df) <- NULL
  aggregated_df <- if (identical(config$mode, "grid")) {
    aggregate_grid_metric_table(summary_df)
  } else {
    aggregate_metric_table(summary_df)
  }

  if (identical(config$mode, "grid")) {
    utils::write.csv(summary_df, file = file.path(result_root, "grid_results.csv"), row.names = FALSE)
    utils::write.csv(aggregated_df, file = file.path(result_root, "grid_aggregated.csv"), row.names = FALSE)
    generate_grid_plots(result_root)
  } else {
    utils::write.csv(summary_df, file = file.path(result_root, "summary.csv"), row.names = FALSE)
    utils::write.csv(aggregated_df, file = file.path(result_root, "aggregated_metrics.csv"), row.names = FALSE)
    generate_slides_2pages(
      result_root = result_root,
      summary_df = summary_df,
      aggregated_df = aggregated_df,
      config = config
    )
  }

  message(sprintf("[simulation] results written to %s", result_root))
}

main()
