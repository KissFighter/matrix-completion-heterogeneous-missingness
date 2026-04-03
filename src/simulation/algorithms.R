apply_two_block_scaling <- function(mat, spec, diag_scale, off_scale) {
  out <- mat
  out[spec$idx1, spec$idx1] <- out[spec$idx1, spec$idx1] * diag_scale
  out[spec$idx2, spec$idx2] <- out[spec$idx2, spec$idx2] * diag_scale
  out[spec$idx1, spec$idx2] <- out[spec$idx1, spec$idx2] * off_scale
  out[spec$idx2, spec$idx1] <- out[spec$idx2, spec$idx1] * off_scale
  out
}

apply_probability_weight <- function(mat, spec, mode = c("sqrt_inv", "inv")) {
  mode <- match.arg(mode)

  if (identical(spec$type, "homogeneous")) {
    scale <- if (identical(mode, "sqrt_inv")) {
      1 / sqrt(spec$p)
    } else {
      1 / spec$p
    }
    return(mat * scale)
  }

  if (identical(mode, "sqrt_inv")) {
    diag_scale <- 1 / sqrt(spec$diag)
    off_scale <- 1 / sqrt(spec$off)
  } else {
    diag_scale <- 1 / spec$diag
    off_scale <- 1 / spec$off
  }

  apply_two_block_scaling(mat = mat, spec = spec, diag_scale = diag_scale, off_scale = off_scale)
}

random_factor_initialization <- function(n, r, jitter = 1e-3) {
  list(
    U = matrix(rnorm(n * r, sd = jitter), nrow = n, ncol = r),
    V = matrix(rnorm(n * r, sd = jitter), nrow = n, ncol = r)
  )
}

pad_factor_rank <- function(U, V, r, jitter) {
  current_rank <- ncol(U)
  if (current_rank >= r) {
    return(list(U = U[, seq_len(r), drop = FALSE], V = V[, seq_len(r), drop = FALSE]))
  }

  extra <- r - current_rank
  list(
    U = cbind(U, matrix(rnorm(nrow(U) * extra, sd = jitter), nrow = nrow(U), ncol = extra)),
    V = cbind(V, matrix(rnorm(nrow(V) * extra, sd = jitter), nrow = nrow(V), ncol = extra))
  )
}

randomized_svd_factors <- function(mat, r, power_iter = 2L, oversample = 2L, jitter = 1e-3) {
  n <- nrow(mat)
  m <- ncol(mat)
  effective_rank <- min(as.integer(r), n, m)

  if (effective_rank <= 0L || max(abs(mat)) < .Machine$double.eps) {
    return(random_factor_initialization(n = n, r = r, jitter = jitter))
  }

  subspace_rank <- min(n, m, effective_rank + as.integer(oversample))
  omega <- matrix(rnorm(m * subspace_rank), nrow = m, ncol = subspace_rank)
  Y <- mat %*% omega
  Q <- qr.Q(qr(Y))

  for (iter in seq_len(as.integer(power_iter))) {
    Z <- crossprod(mat, Q)
    Q <- qr.Q(qr(mat %*% Z))
  }

  B <- crossprod(Q, mat)
  sv <- svd(B, nu = effective_rank, nv = effective_rank)

  left <- Q %*% sv$u[, seq_len(effective_rank), drop = FALSE]
  right <- sv$v[, seq_len(effective_rank), drop = FALSE]
  singular_values <- pmax(sv$d[seq_len(effective_rank)], jitter)
  sigma_half <- diag(sqrt(singular_values), nrow = effective_rank, ncol = effective_rank)

  factors <- list(
    U = left %*% sigma_half,
    V = right %*% sigma_half
  )

  pad_factor_rank(U = factors$U, V = factors$V, r = r, jitter = jitter)
}

build_initialization_matrix <- function(Y_obs, algorithm, missingness_spec, homo_p) {
  if (identical(algorithm, "homo")) {
    return(Y_obs / sqrt(homo_p))
  }

  apply_probability_weight(mat = Y_obs, spec = missingness_spec, mode = "sqrt_inv")
}

initialize_factors <- function(Y_obs, algorithm, missingness_spec, config) {
  init_matrix <- build_initialization_matrix(
    Y_obs = Y_obs,
    algorithm = algorithm,
    missingness_spec = missingness_spec,
    homo_p = config$p_homo
  )

  randomized_svd_factors(
    mat = init_matrix,
    r = config$r,
    power_iter = config$init_power_iter,
    oversample = config$init_oversample,
    jitter = config$init_jitter
  )
}

gradient_weighted_residual <- function(residual_obs, algorithm, missingness_spec, homo_p) {
  if (identical(algorithm, "homo")) {
    return(residual_obs / homo_p)
  }

  apply_probability_weight(mat = residual_obs, spec = missingness_spec, mode = "sqrt_inv")
}

compute_loss_value <- function(residual_obs, U, V, algorithm, missingness_spec, lambda, homo_p) {
  base_loss <- if (identical(algorithm, "homo")) {
    0.5 * sum(residual_obs^2) / homo_p
  } else {
    weighted <- apply_probability_weight(mat = residual_obs, spec = missingness_spec, mode = "sqrt_inv")
    0.5 * sum(weighted^2)
  }

  base_loss + 0.5 * lambda * (sum(U^2) + sum(V^2))
}

fit_weighted_gd <- function(Y_obs, A, algorithm, missingness_spec, config, rng_seed = NULL) {
  if (!is.null(rng_seed)) {
    set.seed(rng_seed)
  }

  initialization <- initialize_factors(
    Y_obs = Y_obs,
    algorithm = algorithm,
    missingness_spec = missingness_spec,
    config = config
  )

  U <- initialization$U
  V <- initialization$V
  current_eta <- config$eta
  loss_history <- numeric(config$max_iter)
  eta_history <- numeric(config$max_iter)
  log_lines <- c(
    sprintf("algorithm=%s", algorithm),
    sprintf("n=%d r=%d max_iter=%d eta=%.3e", nrow(Y_obs), config$r, config$max_iter, config$eta)
  )
  converged <- FALSE
  status <- "max_iter"
  last_loss <- NA_real_
  iterations_completed <- 0L

  for (iter in seq_len(config$max_iter)) {
    M_hat <- tcrossprod(U, V)
    residual_obs <- A * (M_hat - Y_obs)
    current_loss <- compute_loss_value(
      residual_obs = residual_obs,
      U = U,
      V = V,
      algorithm = algorithm,
      missingness_spec = missingness_spec,
      lambda = config$lambda,
      homo_p = config$p_homo
    )

    weighted_residual <- gradient_weighted_residual(
      residual_obs = residual_obs,
      algorithm = algorithm,
      missingness_spec = missingness_spec,
      homo_p = config$p_homo
    )
    grad_U <- weighted_residual %*% V + config$lambda * U
    grad_V <- crossprod(weighted_residual, U) + config$lambda * V
    grad_norm <- sqrt(sum(grad_U^2) + sum(grad_V^2))

    if (!is.finite(current_loss) || !is.finite(grad_norm)) {
      status <- "failed"
      log_lines <- c(log_lines, sprintf("iter=%d status=invalid_loss_or_grad", iter))
      break
    }

    accepted <- FALSE
    trial_eta <- current_eta
    new_loss <- current_loss

    for (attempt in seq_len(config$max_backtracks)) {
      U_candidate <- U - trial_eta * grad_U
      V_candidate <- V - trial_eta * grad_V
      residual_candidate <- A * (tcrossprod(U_candidate, V_candidate) - Y_obs)
      candidate_loss <- compute_loss_value(
        residual_obs = residual_candidate,
        U = U_candidate,
        V = V_candidate,
        algorithm = algorithm,
        missingness_spec = missingness_spec,
        lambda = config$lambda,
        homo_p = config$p_homo
      )

      if (is.finite(candidate_loss) &&
          candidate_loss <= current_loss * config$loss_increase_tolerance) {
        U <- U_candidate
        V <- V_candidate
        new_loss <- candidate_loss
        current_eta <- trial_eta
        accepted <- TRUE
        break
      }

      trial_eta <- trial_eta * config$eta_decay
      if (trial_eta < config$min_eta) {
        break
      }
    }

    if (!accepted) {
      status <- "failed"
      log_lines <- c(
        log_lines,
        sprintf("iter=%d status=backtracking_failed eta=%.3e", iter, current_eta)
      )
      break
    }

    loss_history[[iter]] <- new_loss
    eta_history[[iter]] <- current_eta
    iterations_completed <- iter
    improvement <- abs(current_loss - new_loss) / max(1, abs(current_loss))
    last_loss <- new_loss

    if (config$log_every > 0L && (iter %% config$log_every == 0L || iter == 1L || iter == config$max_iter)) {
      log_lines <- c(
        log_lines,
        sprintf(
          "iter=%d loss=%.6e grad=%.6e eta=%.3e rel_improve=%.3e",
          iter,
          new_loss,
          grad_norm,
          current_eta,
          improvement
        )
      )
    }

    if (improvement <= config$tol) {
      converged <- TRUE
      status <- "converged"
      break
    }
  }

  if (iterations_completed == config$max_iter && !converged && !identical(status, "failed")) {
    status <- "max_iter"
  }

  list(
    U = U,
    V = V,
    iterations = iterations_completed,
    converged = converged,
    status = status,
    final_loss = last_loss,
    loss_history = if (iterations_completed > 0L) {
      loss_history[seq_len(iterations_completed)]
    } else {
      numeric(0L)
    },
    eta_history = if (iterations_completed > 0L) {
      eta_history[seq_len(iterations_completed)]
    } else {
      numeric(0L)
    },
    logs = log_lines
  )
}
