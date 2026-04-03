#!/usr/bin/env Rscript

get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", args[grepl(file_arg, args)])

  if (length(file_path) > 0) {
    return(dirname(normalizePath(file_path[1])))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    active_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(active_path)) {
      return(dirname(normalizePath(active_path)))
    }
  }

  normalizePath(getwd())
}

clip_probabilities <- function(P, lower = 1e-4, upper = 0.9999) {
  pmin(pmax(P, lower), upper)
}

weighted_loss <- function(M_hat, A, M_obs_zero, sqrt_P_inv) {
  0.5 * norm(sqrt_P_inv * A * (M_hat - M_obs_zero), type = "F")^2
}

generate_low_rank_matrix <- function(n, r, noise_sd = 0, symmetric = TRUE) {
  scale_sd <- 1 / sqrt(max(r, 1))
  X_true <- matrix(rnorm(n * r, sd = scale_sd), nrow = n, ncol = r)
  Y_true <- if (symmetric) {
    X_true
  } else {
    matrix(rnorm(n * r, sd = scale_sd), nrow = n, ncol = r)
  }

  signal_matrix <- X_true %*% t(Y_true)
  noise_matrix <- if (noise_sd > 0) {
    matrix(rnorm(n * n, sd = noise_sd), nrow = n, ncol = n)
  } else {
    matrix(0, nrow = n, ncol = n)
  }

  list(
    M_true = signal_matrix + noise_matrix,
    X_true = X_true,
    Y_true = Y_true
  )
}

build_block_membership_matrix <- function(n, k) {
  if (n %% k != 0) {
    stop(sprintf("n=%d must be divisible by k=%d for block construction.", n, k))
  }

  Z <- matrix(0, nrow = n, ncol = k)
  block_size <- n / k
  for (block_id in seq_len(k)) {
    row_start <- (block_id - 1) * block_size + 1
    row_end <- block_id * block_size
    Z[row_start:row_end, block_id] <- 1
  }

  Z
}

generate_block_probability_matrix <- function(n, k, diag_prob, off_diag_prob) {
  B <- matrix(off_diag_prob, nrow = k, ncol = k)
  diag(B) <- diag_prob

  Z <- build_block_membership_matrix(n = n, k = k)

  clip_probabilities(Z %*% B %*% t(Z))
}

generate_two_block_advantage_matrix <- function(n, r, noise_sd = 0, symmetric = TRUE,
                                                base_level = 0.5, contrast = 1.5,
                                                jitter_sd = 0.05) {
  if (n %% 2 != 0) {
    stop("two_block_advantage signal requires an even n.")
  }
  if (r < 2) {
    stop("two_block_advantage signal requires true_rank >= 2.")
  }

  group_sign <- rep(c(1, -1), each = n / 2)
  X_true <- cbind(rep(1, n), group_sign)

  if (r > 2) {
    X_true <- cbind(
      X_true,
      matrix(rnorm(n * (r - 2), sd = 0.2 / sqrt(r)), nrow = n, ncol = r - 2)
    )
  }

  X_true <- X_true + matrix(rnorm(n * r, sd = jitter_sd / sqrt(r)), nrow = n, ncol = r)

  signed_weights <- c(base_level, -contrast, rep(0.25, max(r - 2, 0)))
  Y_true <- sweep(X_true, 2, signed_weights, `*`)
  if (!symmetric) {
    Y_true <- Y_true + matrix(rnorm(n * r, sd = jitter_sd / sqrt(r)), nrow = n, ncol = r)
  }

  signal_matrix <- X_true %*% t(Y_true)
  noise_matrix <- if (noise_sd > 0) {
    matrix(rnorm(n * n, sd = noise_sd), nrow = n, ncol = n)
  } else {
    matrix(0, nrow = n, ncol = n)
  }

  list(
    M_true = signal_matrix + noise_matrix,
    X_true = X_true,
    Y_true = Y_true
  )
}

build_truth_instance <- function(truth_case, seed, n, true_rank, noise_sd, symmetric,
                                 p = NA_real_, k_truth = NA_integer_,
                                 diag_prob = NA_real_, off_diag_prob = NA_real_,
                                 signal_model = "gaussian",
                                 signal_base_level = 0.5,
                                 signal_contrast = 1.5,
                                 signal_jitter_sd = 0.05) {
  set.seed(seed)

  generated <- if (signal_model == "two_block_advantage") {
    generate_two_block_advantage_matrix(
      n = n,
      r = true_rank,
      noise_sd = noise_sd,
      symmetric = symmetric,
      base_level = signal_base_level,
      contrast = signal_contrast,
      jitter_sd = signal_jitter_sd
    )
  } else {
    generate_low_rank_matrix(
      n = n,
      r = true_rank,
      noise_sd = noise_sd,
      symmetric = symmetric
    )
  }

  P_truth <- if (truth_case == "homogeneous") {
    matrix(clip_probabilities(p), nrow = n, ncol = n)
  } else {
    generate_block_probability_matrix(
      n = n,
      k = k_truth,
      diag_prob = diag_prob,
      off_diag_prob = off_diag_prob
    )
  }

  A <- matrix(rbinom(length(P_truth), size = 1, prob = as.vector(P_truth)), nrow = n, ncol = n)
  M_obs_with_na <- generated$M_true
  M_obs_with_na[A == 0] <- NA_real_
  M_obs_zero <- M_obs_with_na
  M_obs_zero[is.na(M_obs_zero)] <- 0

  truth_setting <- if (truth_case == "homogeneous") {
    sprintf("truth p = %.2f", p)
  } else {
    sprintf("truth k = %d, diag = %.2f, off = %.2f", k_truth, diag_prob, off_diag_prob)
  }

  list(
    truth_case = truth_case,
    truth_setting = truth_setting,
    truth_p_rank = if (truth_case == "homogeneous") 1L else as.integer(k_truth),
    seed = seed,
    n = n,
    true_rank = true_rank,
    p = p,
    k_truth = k_truth,
    diag_prob = diag_prob,
    off_diag_prob = off_diag_prob,
    signal_model = signal_model,
    M_true = generated$M_true,
    A = A,
    P_truth = P_truth,
    M_obs_with_na = M_obs_with_na,
    M_obs_zero = M_obs_zero
  )
}

estimate_probability_matrix <- function(A, algorithm, p_rank,
                                        probability_floor = 0.05,
                                        probability_ceiling = 0.95) {
  if (algorithm == "homogeneous") {
    p_hat <- mean(A)
    P_hat <- matrix(
      clip_probabilities(p_hat, lower = probability_floor, upper = probability_ceiling),
      nrow = nrow(A),
      ncol = ncol(A)
    )
    return(list(P_hat = P_hat, algorithm_p_rank = 1L))
  }

  A_mean <- mean(A)
  A_centered <- A - A_mean
  svd_A <- svd(A_centered)
  effective_rank <- max(1L, min(as.integer(p_rank), length(svd_A$d)))
  U_hat <- svd_A$u[, seq_len(effective_rank), drop = FALSE]
  V_hat <- svd_A$v[, seq_len(effective_rank), drop = FALSE]
  Sigma_hat <- diag(svd_A$d[seq_len(effective_rank)], nrow = effective_rank, ncol = effective_rank)
  centered_fit <- U_hat %*% Sigma_hat %*% t(V_hat)
  P_hat <- A_mean + centered_fit
  P_hat <- 0.75 * P_hat + 0.25 * A_mean
  P_hat <- 0.5 * (P_hat + t(P_hat))
  P_hat <- clip_probabilities(P_hat, lower = probability_floor, upper = probability_ceiling)

  list(P_hat = P_hat, algorithm_p_rank = effective_rank)
}

spectral_initialize <- function(M_obs_zero, A, sqrt_P_inv, r, repo_root) {
  init_env <- new.env(parent = baseenv())
  init_env$M_obs <- M_obs_zero
  init_env$A <- A
  init_env$sqrt_P_appro_circ_inv <- sqrt_P_inv
  init_env$r <- r

  sys.source(file.path(repo_root, "src", "common", "initialization.R"), envir = init_env)

  list(
    X = init_env$ini_X,
    Y = init_env$ini_Y
  )
}

compute_recovery_metrics <- function(M_true, M_hat, A, P_truth, M_obs_zero) {
  observed_idx <- A == 1
  missing_idx <- A == 0
  truth_norm <- norm(M_true, type = "F")
  sqrt_P_truth_inv <- sqrt(1 / clip_probabilities(P_truth))

  data.frame(
    relative_fro_error = norm(M_hat - M_true, type = "F") / max(truth_norm, .Machine$double.eps),
    full_rmse = sqrt(mean((M_hat - M_true)^2)),
    observed_rmse = if (any(observed_idx)) {
      sqrt(mean((M_hat[observed_idx] - M_true[observed_idx])^2))
    } else {
      NA_real_
    },
    missing_rmse = if (any(missing_idx)) {
      sqrt(mean((M_hat[missing_idx] - M_true[missing_idx])^2))
    } else {
      NA_real_
    },
    oracle_loss_true_P = weighted_loss(
      M_hat = M_hat,
      A = A,
      M_obs_zero = M_obs_zero,
      sqrt_P_inv = sqrt_P_truth_inv
    ),
    observed_fraction = mean(A)
  )
}

run_training_with_backtracking <- function(initial_X, initial_Y, A, M_obs_zero, sqrt_P_inv,
                                           eta, max_iter, tol, grad_threshold, chunk_size,
                                           min_eta, eta_decay, max_backtracks,
                                           loss_increase_tolerance, progress_every) {
  current_X <- initial_X
  current_Y <- initial_Y
  current_eta <- eta
  total_iterations <- 0L
  total_runtime <- 0

  previous_loss <- weighted_loss(
    M_hat = current_X %*% t(current_Y),
    A = A,
    M_obs_zero = M_obs_zero,
    sqrt_P_inv = sqrt_P_inv
  )

  loss_history <- numeric(0)
  eta_history <- numeric(0)
  chunk_logs <- list()
  status <- "max_iter"
  status_message <- "Reached max_iter."

  chunk_id <- 0L
  while (total_iterations < max_iter) {
    chunk_id <- chunk_id + 1L
    chunk_iter <- min(chunk_size, max_iter - total_iterations)
    attempt <- 1L
    accepted <- FALSE

    while (attempt <= max_backtracks) {
      message(
        sprintf(
          "      chunk %d | attempt %d | eta = %.3e | start_loss = %.6e",
          chunk_id, attempt, current_eta, previous_loss
        )
      )

      fit_chunk <- gradient_descent_rcpp(
        X_t = current_X,
        Y_t = current_Y,
        A = A,
        M_obs = M_obs_zero,
        sqrt_P_appro_circ_inv = sqrt_P_inv,
        eta = current_eta,
        max_iter = chunk_iter,
        tol = tol,
        grad_threshold = grad_threshold,
        progress_every = progress_every
      )

      chunk_loss_history <- as.numeric(fit_chunk$loss_history)
      chunk_final_loss <- if (length(fit_chunk$final_loss) > 0) as.numeric(fit_chunk$final_loss) else NA_real_
      chunk_runtime <- if (!is.null(fit_chunk$runtime_seconds)) {
        as.numeric(fit_chunk$runtime_seconds)
      } else {
        0
      }
      total_runtime <- total_runtime + chunk_runtime

      invalid_chunk <- !is.finite(chunk_final_loss)
      loss_increased <- is.finite(previous_loss) &&
        is.finite(chunk_final_loss) &&
        chunk_final_loss > previous_loss * loss_increase_tolerance

      chunk_logs[[length(chunk_logs) + 1L]] <- data.frame(
        chunk = chunk_id,
        attempt = attempt,
        eta = current_eta,
        start_loss = previous_loss,
        end_loss = chunk_final_loss,
        iterations = length(chunk_loss_history),
        accepted = !(invalid_chunk || loss_increased),
        runtime_seconds = chunk_runtime,
        reason = if (invalid_chunk) {
          "invalid_loss"
        } else if (loss_increased) {
          "loss_increase"
        } else if (length(chunk_loss_history) < chunk_iter) {
          "converged"
        } else {
          "accepted"
        },
        stringsAsFactors = FALSE
      )

      if (invalid_chunk || loss_increased) {
        next_eta <- current_eta * eta_decay
        message(
          sprintf(
            "        rejected | end_loss = %s | eta -> %.3e",
            if (is.finite(chunk_final_loss)) sprintf("%.6e", chunk_final_loss) else "NA/Inf",
            next_eta
          )
        )
        current_eta <- next_eta

        if (current_eta < min_eta || attempt == max_backtracks) {
          status <- "failed"
          status_message <- "Backtracking exhausted because loss became invalid or increased."
          break
        }

        attempt <- attempt + 1L
        next
      }

      current_X <- fit_chunk$X
      current_Y <- fit_chunk$Y
      loss_history <- c(loss_history, chunk_loss_history)
      eta_history <- c(eta_history, rep(current_eta, length(chunk_loss_history)))
      total_iterations <- total_iterations + length(chunk_loss_history)
      previous_loss <- chunk_final_loss
      accepted <- TRUE

      message(
        sprintf(
          "        accepted | end_loss = %.6e | total_iter = %d",
          chunk_final_loss, total_iterations
        )
      )

      if (length(chunk_loss_history) < chunk_iter) {
        status <- "converged"
        status_message <- "Converged before max_iter."
      }

      break
    }

    if (!accepted || status == "converged") {
      break
    }
  }

  list(
    X = current_X,
    Y = current_Y,
    loss_history = loss_history,
    eta_history = eta_history,
    final_loss = if (length(loss_history) > 0) tail(loss_history, 1) else previous_loss,
    total_iterations = total_iterations,
    total_runtime = total_runtime,
    final_eta = current_eta,
    status = status,
    message = status_message,
    chunk_log = if (length(chunk_logs) > 0) do.call(rbind, chunk_logs) else data.frame()
  )
}

build_run_id <- function(instance, algorithm) {
  if (instance$truth_case == "homogeneous") {
    sprintf(
      "truth=%s_alg=%s_n=%d_r=%d_p=%.2f_seed=%d",
      instance$truth_case, algorithm, instance$n, instance$true_rank, instance$p, instance$seed
    )
  } else {
    sprintf(
      "truth=%s_alg=%s_n=%d_r=%d_k=%d_diag=%.2f_off=%.2f_seed=%d",
      instance$truth_case, algorithm, instance$n, instance$true_rank,
      instance$k_truth, instance$diag_prob, instance$off_diag_prob, instance$seed
    )
  }
}

save_run_outputs <- function(run_dir, instance, algorithm, P_hat, M_hat, loss_history_df,
                             chunk_log_df, summary_row) {
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)

  write.csv(instance$M_true, file = file.path(run_dir, "true_matrix.csv"), row.names = FALSE)
  write.csv(instance$M_obs_with_na, file = file.path(run_dir, "observed_matrix.csv"), row.names = FALSE)
  write.csv(instance$A, file = file.path(run_dir, "mask_matrix.csv"), row.names = FALSE)
  write.csv(instance$P_truth, file = file.path(run_dir, "ground_truth_probability_matrix.csv"), row.names = FALSE)
  write.csv(P_hat, file = file.path(run_dir, "estimated_probability_matrix.csv"), row.names = FALSE)
  write.csv(M_hat, file = file.path(run_dir, "recovered_matrix.csv"), row.names = FALSE)
  write.csv(loss_history_df, file = file.path(run_dir, "loss_history.csv"), row.names = FALSE)
  write.csv(chunk_log_df, file = file.path(run_dir, "chunk_log.csv"), row.names = FALSE)
  write.csv(summary_row, file = file.path(run_dir, "metrics.csv"), row.names = FALSE)
}

run_algorithm_on_instance <- function(instance, algorithm, repo_root, output_root, config) {
  message(
    sprintf(
      "    algorithm = %s | truth = %s | seed = %d",
      algorithm, instance$truth_case, instance$seed
    )
  )

  P_estimation <- estimate_probability_matrix(
    A = instance$A,
    algorithm = algorithm,
    p_rank = instance$truth_p_rank,
    probability_floor = config$training_probability_floor,
    probability_ceiling = config$training_probability_ceiling
  )
  P_hat <- P_estimation$P_hat
  sqrt_P_hat_inv <- sqrt(1 / clip_probabilities(P_hat))

  initialization <- spectral_initialize(
    M_obs_zero = instance$M_obs_zero,
    A = instance$A,
    sqrt_P_inv = sqrt_P_hat_inv,
    r = instance$true_rank,
    repo_root = repo_root
  )

  training <- run_training_with_backtracking(
    initial_X = initialization$X,
    initial_Y = initialization$Y,
    A = instance$A,
    M_obs_zero = instance$M_obs_zero,
    sqrt_P_inv = sqrt_P_hat_inv,
    eta = config$eta,
    max_iter = config$max_iter,
    tol = config$tol,
    grad_threshold = config$grad_threshold,
    chunk_size = config$chunk_size,
    min_eta = config$min_eta,
    eta_decay = config$eta_decay,
    max_backtracks = config$max_backtracks,
    loss_increase_tolerance = config$loss_increase_tolerance,
    progress_every = config$progress_every
  )

  M_hat <- training$X %*% t(training$Y)
  recovery_metrics <- compute_recovery_metrics(
    M_true = instance$M_true,
    M_hat = M_hat,
    A = instance$A,
    P_truth = instance$P_truth,
    M_obs_zero = instance$M_obs_zero
  )

  run_id <- build_run_id(instance, algorithm)
  run_dir <- file.path(output_root, instance$truth_case, algorithm, run_id)

  loss_history_df <- data.frame(
    truth_case = instance$truth_case,
    truth_setting = instance$truth_setting,
    algorithm = algorithm,
    run_id = run_id,
    seed = instance$seed,
    n = instance$n,
    true_rank = instance$true_rank,
    iteration = seq_along(training$loss_history),
    loss = training$loss_history,
    eta = training$eta_history,
    stringsAsFactors = FALSE
  )

  summary_row <- cbind(
    data.frame(
      truth_case = instance$truth_case,
      truth_setting = instance$truth_setting,
      algorithm = algorithm,
      run_id = run_id,
      seed = instance$seed,
      n = instance$n,
      true_rank = instance$true_rank,
      truth_p = instance$p,
      truth_k = instance$k_truth,
      truth_diag_prob = instance$diag_prob,
      truth_off_diag_prob = instance$off_diag_prob,
      signal_model = instance$signal_model,
      algorithm_p_rank = P_estimation$algorithm_p_rank,
      initial_eta = config$eta,
      final_eta = training$final_eta,
      max_iter = config$max_iter,
      total_iterations = training$total_iterations,
      final_training_loss = training$final_loss,
      elapsed_seconds = training$total_runtime,
      status = training$status,
      message = training$message,
      result_dir = run_dir,
      stringsAsFactors = FALSE
    ),
    recovery_metrics
  )

  save_run_outputs(
    run_dir = run_dir,
    instance = instance,
    algorithm = algorithm,
    P_hat = P_hat,
    M_hat = M_hat,
    loss_history_df = loss_history_df,
    chunk_log_df = training$chunk_log,
    summary_row = summary_row
  )

  list(summary = summary_row, loss_history = loss_history_df)
}

create_loss_plots <- function(output_root, all_losses) {
  plot_df <- all_losses[is.finite(all_losses$loss), , drop = FALSE]
  if (nrow(plot_df) == 0) {
    return(invisible(NULL))
  }

  algorithm_colors <- c(
    homogeneous = "#1f77b4",
    heterogeneous = "#d62728"
  )

  plot_df$panel <- paste0(
    "n = ", plot_df$n, "\n",
    "rank(M*) = ", plot_df$true_rank, "\n",
    ifelse(plot_df$truth_case == "homogeneous", "Truth P: homogeneous", "Truth P: heterogeneous"),
    "\n",
    plot_df$truth_setting
  )

  raw_plot <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(x = iteration, y = loss, group = run_id, color = algorithm)
  ) +
    ggplot2::geom_line(alpha = 0.5, linewidth = 0.7) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_color_manual(values = algorithm_colors) +
    ggplot2::labs(
      title = "Loss Reduction Over Iterations",
      x = "Iteration",
      y = "Loss",
      color = "Algorithm"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      legend.position = "bottom",
      plot.background = ggplot2::element_rect(fill = "white", color = "white"),
      panel.background = ggplot2::element_rect(fill = "white", color = "white"),
      panel.grid.minor = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = "grey92", color = "grey75"),
      strip.text = ggplot2::element_text(color = "black", face = "bold"),
      plot.title = ggplot2::element_text(color = "black", face = "bold"),
      axis.title = ggplot2::element_text(color = "black"),
      axis.text = ggplot2::element_text(color = "black"),
      legend.background = ggplot2::element_rect(fill = "white", color = "white"),
      legend.key = ggplot2::element_rect(fill = "white", color = "white"),
      legend.text = ggplot2::element_text(color = "black"),
      legend.title = ggplot2::element_text(color = "black")
    )

  if (all(plot_df$loss > 0)) {
    raw_plot <- raw_plot + ggplot2::scale_y_log10()
  }

  ggplot2::ggsave(
    file.path(output_root, "loss_reduction_over_iterations_raw.png"),
    raw_plot,
    width = 13,
    height = 8,
    dpi = 300,
    bg = "white"
  )

  mean_loss_df <- dplyr::summarise(
    dplyr::group_by(plot_df, n, true_rank, truth_case, truth_setting, panel, algorithm, iteration),
    mean_loss = mean(loss),
    .groups = "drop"
  )

  mean_plot <- ggplot2::ggplot(
    mean_loss_df,
    ggplot2::aes(x = iteration, y = mean_loss, color = algorithm)
  ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_color_manual(values = algorithm_colors) +
    ggplot2::labs(
      title = "Mean Loss Reduction Over Iterations",
      x = "Iteration",
      y = "Mean Loss",
      color = "Algorithm"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      legend.position = "bottom",
      plot.background = ggplot2::element_rect(fill = "white", color = "white"),
      panel.background = ggplot2::element_rect(fill = "white", color = "white"),
      panel.grid.minor = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = "grey92", color = "grey75"),
      strip.text = ggplot2::element_text(color = "black", face = "bold"),
      plot.title = ggplot2::element_text(color = "black", face = "bold"),
      axis.title = ggplot2::element_text(color = "black"),
      axis.text = ggplot2::element_text(color = "black"),
      legend.background = ggplot2::element_rect(fill = "white", color = "white"),
      legend.key = ggplot2::element_rect(fill = "white", color = "white"),
      legend.text = ggplot2::element_text(color = "black"),
      legend.title = ggplot2::element_text(color = "black")
    )

  if (all(mean_loss_df$mean_loss > 0)) {
    mean_plot <- mean_plot + ggplot2::scale_y_log10()
  }

  ggplot2::ggsave(
    file.path(output_root, "loss_reduction_over_iterations_mean.png"),
    mean_plot,
    width = 13,
    height = 8,
    dpi = 300,
    bg = "white"
  )
}

save_aggregated_metrics <- function(output_root, summary_df) {
  aggregated <- dplyr::summarise(
    dplyr::group_by(summary_df, n, true_rank, truth_case, truth_setting, algorithm),
    runs = dplyr::n(),
    mean_final_training_loss = mean(final_training_loss, na.rm = TRUE),
    sd_final_training_loss = stats::sd(final_training_loss, na.rm = TRUE),
    mean_oracle_loss_true_P = mean(oracle_loss_true_P, na.rm = TRUE),
    sd_oracle_loss_true_P = stats::sd(oracle_loss_true_P, na.rm = TRUE),
    mean_relative_fro_error = mean(relative_fro_error, na.rm = TRUE),
    sd_relative_fro_error = stats::sd(relative_fro_error, na.rm = TRUE),
    mean_full_rmse = mean(full_rmse, na.rm = TRUE),
    sd_full_rmse = stats::sd(full_rmse, na.rm = TRUE),
    mean_observed_rmse = mean(observed_rmse, na.rm = TRUE),
    sd_observed_rmse = stats::sd(observed_rmse, na.rm = TRUE),
    mean_missing_rmse = mean(missing_rmse, na.rm = TRUE),
    sd_missing_rmse = stats::sd(missing_rmse, na.rm = TRUE),
    mean_elapsed_seconds = mean(elapsed_seconds, na.rm = TRUE),
    .groups = "drop"
  )

  write.csv(aggregated, file = file.path(output_root, "aggregated_metrics.csv"), row.names = FALSE)
}

script_dir <- get_script_dir()
repo_root <- normalizePath(file.path(script_dir, ".."))
args <- commandArgs(trailingOnly = TRUE)
smoke_test <- "--smoke-test" %in% args
medium_run <- "--medium-run" %in% args
rank_sweep <- "--rank-sweep" %in% args
fine_block_run <- "--fine-block-run" %in% args
hetero_advantage_run <- "--hetero-advantage-run" %in% args
hetero_advantage_large_run <- "--hetero-advantage-large-run" %in% args

suppressPackageStartupMessages({
  library(Rcpp)
  library(ggplot2)
  library(dplyr)
})

Rcpp::sourceCpp(file.path(repo_root, "src", "common", "gradient_descent_rcpp.cpp"))

config <- list(
  output_root = file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison"),
  algorithms = c("homogeneous", "heterogeneous"),
  seeds = 2025:2029,
  n_values = 120L,
  true_rank_values = c(2L, 3L),
  noise_sd = 1e-4,
  symmetric = TRUE,
  eta = 1e-3,
  max_iter = 8000L,
  tol = 1e-5,
  grad_threshold = 1e-3,
  chunk_size = 250L,
  min_eta = 1e-8,
  eta_decay = 0.5,
  max_backtracks = 6L,
  loss_increase_tolerance = 1.05,
  progress_every = 100L,
  training_probability_floor = 0.05,
  training_probability_ceiling = 0.95,
  signal_model = "gaussian",
  signal_base_level = 0.5,
  signal_contrast = 1.5,
  signal_jitter_sd = 0.05,
  homogeneous_truth_p_values = c(0.3, 0.5, 0.7),
  heterogeneous_truth_k_values = c(2L, 3L),
  heterogeneous_truth_diag_prob_values = c(0.65, 0.8),
  heterogeneous_truth_off_diag_prob = 0.2
)

if (smoke_test) {
  config$seeds <- 2025:2026
  config$n_values <- 60L
  config$true_rank_values <- 2L
  config$max_iter <- 600L
  config$chunk_size <- 100L
  config$progress_every <- 50L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- 2L
  config$heterogeneous_truth_diag_prob_values <- 0.75
}

if (medium_run) {
  config$output_root <- file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison_medium")
  config$seeds <- 2025:2034
  config$n_values <- c(100L, 200L)
  config$true_rank_values <- 2L
  config$max_iter <- 1500L
  config$chunk_size <- 150L
  config$progress_every <- 150L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- 2L
  config$heterogeneous_truth_diag_prob_values <- 0.75
}

if (rank_sweep) {
  config$output_root <- file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison_rank_sweep")
  config$seeds <- 2025:2027
  config$n_values <- c(100L, 200L)
  config$true_rank_values <- c(1L, 2L, 4L)
  config$max_iter <- 1500L
  config$chunk_size <- 150L
  config$progress_every <- 150L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- c(2L, 4L)
  config$heterogeneous_truth_diag_prob_values <- 0.75
}

if (fine_block_run) {
  config$output_root <- file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison_fine_block")
  config$seeds <- 2025:2027
  config$n_values <- c(96L, 192L)
  config$true_rank_values <- c(2L, 4L)
  config$max_iter <- 1500L
  config$chunk_size <- 150L
  config$progress_every <- 150L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- c(4L, 8L)
  config$heterogeneous_truth_diag_prob_values <- 0.75
}

if (hetero_advantage_run) {
  config$output_root <- file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison_hetero_advantage")
  config$seeds <- 2025:2027
  config$n_values <- c(160L, 320L)
  config$true_rank_values <- 2L
  config$max_iter <- 2500L
  config$chunk_size <- 250L
  config$progress_every <- 250L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- 2L
  config$heterogeneous_truth_diag_prob_values <- 0.90
  config$heterogeneous_truth_off_diag_prob <- 0.10
  config$signal_model <- "two_block_advantage"
  config$signal_base_level <- 0.25
  config$signal_contrast <- 2.25
  config$signal_jitter_sd <- 0.03
}

if (hetero_advantage_large_run) {
  config$output_root <- file.path(repo_root, "results", "numerical_simulation", "summaries", "numerical_simulation_comparison_hetero_advantage_large")
  config$seeds <- 2025:2026
  config$n_values <- c(320L, 640L)
  config$true_rank_values <- 2L
  config$eta <- 2.5e-4
  config$max_iter <- 4000L
  config$chunk_size <- 200L
  config$progress_every <- 200L
  config$homogeneous_truth_p_values <- 0.5
  config$heterogeneous_truth_k_values <- 2L
  config$heterogeneous_truth_diag_prob_values <- 0.90
  config$heterogeneous_truth_off_diag_prob <- 0.10
  config$signal_model <- "two_block_advantage"
  config$signal_base_level <- 0.25
  config$signal_contrast <- 2.25
  config$signal_jitter_sd <- 0.03
}

dir.create(config$output_root, recursive = TRUE, showWarnings = FALSE)

truth_tasks <- list()

homogeneous_truth_grid <- expand.grid(
  truth_case = "homogeneous",
  seed = config$seeds,
  n = config$n_values,
  true_rank = config$true_rank_values,
  p = config$homogeneous_truth_p_values,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
truth_tasks[[length(truth_tasks) + 1L]] <- homogeneous_truth_grid

heterogeneous_truth_grid <- expand.grid(
  truth_case = "heterogeneous",
  seed = config$seeds,
  n = config$n_values,
  true_rank = config$true_rank_values,
  k_truth = config$heterogeneous_truth_k_values,
  diag_prob = config$heterogeneous_truth_diag_prob_values,
  off_diag_prob = config$heterogeneous_truth_off_diag_prob,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
heterogeneous_truth_grid <- heterogeneous_truth_grid[
  heterogeneous_truth_grid$n %% heterogeneous_truth_grid$k_truth == 0,
  ,
  drop = FALSE
]
truth_tasks[[length(truth_tasks) + 1L]] <- heterogeneous_truth_grid

truth_grid <- dplyr::bind_rows(truth_tasks)

summary_rows <- list()
loss_rows <- list()

for (row_id in seq_len(nrow(truth_grid))) {
  task <- as.list(truth_grid[row_id, , drop = FALSE])
  message("")
  message(
    sprintf(
      "[dataset %d/%d] truth = %s | seed = %d | n = %d | rank = %d",
      row_id, nrow(truth_grid), task$truth_case, task$seed, task$n, task$true_rank
    )
  )

  instance <- build_truth_instance(
    truth_case = task$truth_case,
    seed = task$seed,
    n = task$n,
    true_rank = task$true_rank,
    noise_sd = config$noise_sd,
    symmetric = config$symmetric,
    p = if ("p" %in% names(task)) task$p else NA_real_,
    k_truth = if ("k_truth" %in% names(task)) task$k_truth else NA_integer_,
    diag_prob = if ("diag_prob" %in% names(task)) task$diag_prob else NA_real_,
    off_diag_prob = if ("off_diag_prob" %in% names(task)) task$off_diag_prob else NA_real_,
    signal_model = config$signal_model,
    signal_base_level = config$signal_base_level,
    signal_contrast = config$signal_contrast,
    signal_jitter_sd = config$signal_jitter_sd
  )

  for (algorithm in config$algorithms) {
    result <- run_algorithm_on_instance(
      instance = instance,
      algorithm = algorithm,
      repo_root = repo_root,
      output_root = config$output_root,
      config = config
    )

    summary_rows[[length(summary_rows) + 1L]] <- result$summary
    loss_rows[[length(loss_rows) + 1L]] <- result$loss_history
  }

  current_summary <- dplyr::bind_rows(summary_rows)
  current_losses <- dplyr::bind_rows(loss_rows)

  write.csv(current_summary, file = file.path(config$output_root, "summary.csv"), row.names = FALSE)
  write.csv(current_losses, file = file.path(config$output_root, "all_loss_histories.csv"), row.names = FALSE)
  save_aggregated_metrics(config$output_root, current_summary)
  create_loss_plots(config$output_root, current_losses)
}

message("")
message("Synthetic comparison experiments finished.")
