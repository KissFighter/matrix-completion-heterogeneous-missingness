clip_probabilities <- function(x, pmin = 1e-3, upper = 1.0) {
  pmin(pmax(x, pmin), upper)
}

build_two_block_groups <- function(n) {
  if (n %% 2L != 0L) {
    stop(sprintf("two-block construction requires even n, got %d.", n))
  }

  groups <- rep(1:2, each = n / 2L)
  signs <- ifelse(groups == 1L, 1, -1)

  list(
    groups = groups,
    signs = signs,
    idx1 = which(groups == 1L),
    idx2 = which(groups == 2L)
  )
}

generate_gaussian_low_rank_truth <- function(n, r, sigma = 0, symmetric = FALSE) {
  U <- matrix(rnorm(n * r), nrow = n, ncol = r)
  V <- if (isTRUE(symmetric)) {
    U
  } else {
    matrix(rnorm(n * r), nrow = n, ncol = r)
  }

  signal <- U %*% t(V)
  noise <- if (sigma > 0) {
    matrix(rnorm(n * n, sd = sigma), nrow = n, ncol = n)
  } else {
    matrix(0, nrow = n, ncol = n)
  }

  list(
    matrix_case = "gaussian_low_rank",
    M_true = signal + noise,
    signal = signal,
    factors = list(U = U, V = V)
  )
}

generate_two_block_advantage_truth <- function(n, sigma = 0, base_level = 0.25, contrast = -2.25) {
  block <- build_two_block_groups(n)
  signal <- outer(block$signs, block$signs) * contrast + base_level
  noise <- if (sigma > 0) {
    matrix(rnorm(n * n, sd = sigma), nrow = n, ncol = n)
  } else {
    matrix(0, nrow = n, ncol = n)
  }

  list(
    matrix_case = "two_block_advantage",
    M_true = signal + noise,
    signal = signal,
    block = block,
    formula = list(
      base_level = base_level,
      contrast = contrast
    )
  )
}

generate_truth_matrix <- function(matrix_case, n, r, sigma, base_level, contrast, symmetric = TRUE) {
  if (identical(matrix_case, "gaussian_low_rank")) {
    return(generate_gaussian_low_rank_truth(
      n = n,
      r = r,
      sigma = sigma,
      symmetric = symmetric
    ))
  }

  if (identical(matrix_case, "two_block_advantage")) {
    return(generate_two_block_advantage_truth(
      n = n,
      sigma = sigma,
      base_level = base_level,
      contrast = contrast
    ))
  }

  stop(sprintf("Unsupported matrix_case: %s", matrix_case))
}
