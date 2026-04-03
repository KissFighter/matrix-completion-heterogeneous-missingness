sample_full_pairs <- function(n, size) {
  list(
    i = sample.int(n, size = size, replace = TRUE),
    j = sample.int(n, size = size, replace = TRUE)
  )
}

sample_mask_condition_pairs <- function(A, size, observed = FALSE, max_rounds = 50L) {
  n <- nrow(A)
  target <- if (isTRUE(observed)) 1 else 0
  out_i <- integer(0L)
  out_j <- integer(0L)
  rounds <- 0L

  while (length(out_i) < size && rounds < max_rounds) {
    rounds <- rounds + 1L
    need <- size - length(out_i)
    batch <- max(need * 2L, 4096L)
    i <- sample.int(n, size = batch, replace = TRUE)
    j <- sample.int(n, size = batch, replace = TRUE)
    keep <- A[cbind(i, j)] == target

    if (any(keep)) {
      out_i <- c(out_i, i[keep])
      out_j <- c(out_j, j[keep])
    }
  }

  if (!length(out_i)) {
    return(NULL)
  }

  list(
    i = out_i[seq_len(min(size, length(out_i)))],
    j = out_j[seq_len(min(size, length(out_j)))]
  )
}

sample_low_probability_pairs <- function(spec, size) {
  if (identical(spec$type, "homogeneous")) {
    return(NULL)
  }

  n_half <- floor(size / 2L)
  remainder <- size - n_half

  list(
    i = c(
      sample(spec$idx1, size = n_half, replace = TRUE),
      sample(spec$idx2, size = remainder, replace = TRUE)
    ),
    j = c(
      sample(spec$idx2, size = n_half, replace = TRUE),
      sample(spec$idx1, size = remainder, replace = TRUE)
    )
  )
}

pair_truth_values <- function(M_true, pairs) {
  M_true[cbind(pairs$i, pairs$j)]
}

pair_prediction_values <- function(U, V, pairs) {
  rowSums(U[pairs$i, , drop = FALSE] * V[pairs$j, , drop = FALSE])
}

pair_rmse <- function(M_true, U, V, pairs) {
  if (is.null(pairs) || !length(pairs$i)) {
    return(NA_real_)
  }

  truth <- pair_truth_values(M_true, pairs)
  prediction <- pair_prediction_values(U, V, pairs)
  sqrt(mean((prediction - truth)^2))
}

metrics_mc <- function(M_true, U, V, A, missingness_spec,
                       sample_full = 200000L,
                       sample_missing = 200000L,
                       sample_low = 200000L,
                       sample_observed = 200000L) {
  n <- nrow(M_true)
  full_pairs <- sample_full_pairs(n = n, size = sample_full)
  missing_pairs <- sample_mask_condition_pairs(A = A, size = sample_missing, observed = FALSE)
  observed_pairs <- sample_mask_condition_pairs(A = A, size = sample_observed, observed = TRUE)
  low_prob_pairs <- sample_low_probability_pairs(spec = missingness_spec, size = sample_low)

  full_rmse <- pair_rmse(M_true = M_true, U = U, V = V, pairs = full_pairs)
  missing_rmse <- pair_rmse(M_true = M_true, U = U, V = V, pairs = missing_pairs)
  observed_rmse <- pair_rmse(M_true = M_true, U = U, V = V, pairs = observed_pairs)
  low_prob_rmse <- pair_rmse(M_true = M_true, U = U, V = V, pairs = low_prob_pairs)

  data.frame(
    metric_type = "mc",
    full_rmse = full_rmse,
    missing_rmse = missing_rmse,
    low_prob_rmse = low_prob_rmse,
    observed_rmse = observed_rmse,
    full_rmse_mc = full_rmse,
    missing_rmse_mc = missing_rmse,
    low_prob_rmse_mc = low_prob_rmse,
    observed_rmse_mc = observed_rmse,
    observed_fraction = mean(A),
    missing_fraction = 1 - mean(A),
    stringsAsFactors = FALSE
  )
}
