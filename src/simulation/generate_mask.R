build_Z <- function(n, k) {
  if (n %% k != 0L) {
    stop(sprintf("n=%d must be divisible by k=%d.", n, k))
  }

  block_size <- n %/% k
  Z <- matrix(0, nrow = n, ncol = k)
  for (block_id in seq_len(k)) {
    rows <- ((block_id - 1L) * block_size + 1L):(block_id * block_size)
    Z[rows, block_id] <- 1
  }

  Z
}

build_block_indices <- function(n, k) {
  if (n %% k != 0L) {
    stop(sprintf("n=%d must be divisible by k=%d.", n, k))
  }

  block_size <- n %/% k
  lapply(seq_len(k), function(block_id) {
    ((block_id - 1L) * block_size + 1L):(block_id * block_size)
  })
}

build_block_ids <- function(n, k) {
  rep(seq_len(k), each = n %/% k)
}

build_P_from_ZB <- function(n, k, B) {
  Z <- build_Z(n = n, k = k)
  clip_probabilities(Z %*% B %*% t(Z), pmin = 0, upper = 1)
}

build_B_diag_off <- function(k, diag, off) {
  B <- matrix(off, nrow = k, ncol = k)
  diag(B) <- diag
  clip_probabilities(B, pmin = 0, upper = 1)
}

build_B_random_symmetric <- function(k, diag, off, jitter, seed) {
  base_B <- build_B_diag_off(k = k, diag = diag, off = off)
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    } else {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  }, add = TRUE)

  set.seed(seed)
  R <- matrix(rnorm(k * k), nrow = k, ncol = k)
  R <- 0.5 * (R + t(R))
  R <- R - mean(R)
  B <- base_B + jitter * R
  clip_probabilities(B, pmin = 0, upper = 1)
}

build_block_pair_matrix <- function(k, include_diagonal = TRUE) {
  pairs <- expand.grid(block_i = seq_len(k), block_j = seq_len(k), stringsAsFactors = FALSE)
  if (!include_diagonal) {
    pairs <- pairs[pairs$block_i != pairs$block_j, , drop = FALSE]
  }
  as.matrix(pairs)
}

quantile_low_prob_threshold <- function(P, q_low) {
  as.numeric(stats::quantile(as.vector(P), probs = q_low, type = 1, names = FALSE))
}

build_missingness_spec <- function(truth_case, n, p_homo, diag_prob, off_prob, pmin,
                                   block = NULL, k = 2L, B = NULL, B_mode = "diag_off",
                                   B_jitter = 0.05, B_seed = NA_integer_, q_low = 0.20) {
  if (identical(truth_case, "homogeneous")) {
    p_value <- clip_probabilities(p_homo, pmin = pmin)
    return(list(
      truth_case = truth_case,
      n = n,
      type = "homogeneous",
      p = as.numeric(p_value),
      pmin = pmin,
      low_prob_definition = NA_character_,
      q_low = NA_real_
    ))
  }

  k <- as.integer(k)
  if (is.null(B)) {
    if (identical(B_mode, "random_sym")) {
      B <- build_B_random_symmetric(
        k = k,
        diag = diag_prob,
        off = off_prob,
        jitter = B_jitter,
        seed = B_seed
      )
    } else {
      B <- build_B_diag_off(k = k, diag = diag_prob, off = off_prob)
    }
  }

  B <- clip_probabilities(B, pmin = pmin)
  block_indices <- build_block_indices(n = n, k = k)
  block_ids <- build_block_ids(n = n, k = k)
  P <- build_P_from_ZB(n = n, k = k, B = B)
  low_prob_threshold <- quantile_low_prob_threshold(P = P, q_low = q_low)
  low_prob_block_pairs <- which(B <= low_prob_threshold, arr.ind = TRUE)
  if (!nrow(low_prob_block_pairs)) {
    low_prob_block_pairs <- matrix(c(1L, 1L), ncol = 2L)
  }

  list(
    truth_case = truth_case,
    n = n,
    type = "k_block",
    k = k,
    B = B,
    B_mode = B_mode,
    B_jitter = B_jitter,
    B_seed = B_seed,
    diag = diag_prob,
    off = off_prob,
    P = P,
    pmin = pmin,
    block_indices = block_indices,
    block_ids = block_ids,
    within_block_pairs = cbind(seq_len(k), seq_len(k)),
    between_block_pairs = build_block_pair_matrix(k = k, include_diagonal = FALSE),
    low_prob_threshold = low_prob_threshold,
    low_prob_block_pairs = low_prob_block_pairs,
    low_prob_definition = "bottom_quantile",
    q_low = q_low
  )
}

materialize_probability_matrix <- function(spec) {
  if (identical(spec$type, "homogeneous")) {
    return(matrix(spec$p, nrow = spec$n, ncol = spec$n))
  }

  spec$P
}

sample_mask_from_spec <- function(spec) {
  n <- spec$n

  if (identical(spec$type, "homogeneous")) {
    A <- matrix(rbinom(n * n, size = 1L, prob = spec$p), nrow = n, ncol = n)
    storage.mode(A) <- "double"
    return(A)
  }

  A <- matrix(0, nrow = n, ncol = n)
  for (block_i in seq_len(spec$k)) {
    rows <- spec$block_indices[[block_i]]
    for (block_j in seq_len(spec$k)) {
      cols <- spec$block_indices[[block_j]]
      prob <- spec$B[block_i, block_j]
      A[rows, cols] <- matrix(
        rbinom(length(rows) * length(cols), size = 1L, prob = prob),
        nrow = length(rows),
        ncol = length(cols)
      )
    }
  }

  storage.mode(A) <- "double"
  A
}

observe_matrix <- function(M_true, A) {
  A * M_true
}

apply_block_scaling <- function(mat, spec, scale_matrix) {
  out <- mat
  for (block_i in seq_len(spec$k)) {
    rows <- spec$block_indices[[block_i]]
    for (block_j in seq_len(spec$k)) {
      cols <- spec$block_indices[[block_j]]
      out[rows, cols] <- out[rows, cols] * scale_matrix[block_i, block_j]
    }
  }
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

  scale_matrix <- if (identical(mode, "sqrt_inv")) {
    1 / sqrt(spec$B)
  } else {
    1 / spec$B
  }
  apply_block_scaling(mat = mat, spec = spec, scale_matrix = scale_matrix)
}

probability_at_pairs <- function(spec, i, j) {
  if (identical(spec$type, "homogeneous")) {
    return(rep.int(spec$p, length(i)))
  }

  spec$B[cbind(spec$block_ids[i], spec$block_ids[j])]
}

is_low_probability_pairs <- function(spec, i, j) {
  if (identical(spec$type, "homogeneous")) {
    return(rep.int(FALSE, length(i)))
  }

  probability_at_pairs(spec = spec, i = i, j = j) <= spec$low_prob_threshold
}

mean_probability <- function(spec) {
  if (identical(spec$type, "homogeneous")) {
    return(spec$p)
  }

  mean(spec$B)
}

sample_pairs_from_block_pairs <- function(spec, block_pairs, size) {
  if (is.null(block_pairs) || !nrow(block_pairs)) {
    return(NULL)
  }

  chosen <- sample.int(nrow(block_pairs), size = size, replace = TRUE)
  pair_idx <- block_pairs[chosen, , drop = FALSE]
  i <- integer(size)
  j <- integer(size)

  for (idx in seq_len(size)) {
    block_i <- pair_idx[idx, 1L]
    block_j <- pair_idx[idx, 2L]
    i[idx] <- sample(spec$block_indices[[block_i]], size = 1L)
    j[idx] <- sample(spec$block_indices[[block_j]], size = 1L)
  }

  list(i = i, j = j)
}

sample_low_probability_pairs <- function(spec, size) {
  if (identical(spec$type, "homogeneous")) {
    return(NULL)
  }

  sample_pairs_from_block_pairs(spec = spec, block_pairs = spec$low_prob_block_pairs, size = size)
}

sample_within_block_pairs <- function(spec, size) {
  if (identical(spec$type, "homogeneous")) {
    return(NULL)
  }

  sample_pairs_from_block_pairs(spec = spec, block_pairs = spec$within_block_pairs, size = size)
}

sample_between_block_pairs <- function(spec, size) {
  if (identical(spec$type, "homogeneous")) {
    return(NULL)
  }

  sample_pairs_from_block_pairs(spec = spec, block_pairs = spec$between_block_pairs, size = size)
}
