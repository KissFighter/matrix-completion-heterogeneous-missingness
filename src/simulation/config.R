synthetic2_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", args[grepl(file_arg, args)])

  if (length(file_path) > 0L) {
    return(dirname(normalizePath(file_path[1L])))
  }

  normalizePath(getwd())
}

synthetic2_default_config <- function() {
  list(
    mode = "sanity",
    output_name = NULL,
    matrix_case = "two_block_advantage",
    truth_cases = c("homogeneous", "heterogeneous"),
    algorithms = c("homo", "hetero_oracleP"),
    algorithm_list = c("homo", "hetero_oracleP"),
    r = 2L,
    sigma = 1e-4,
    eta = 1e-4,
    mega_eta = 5e-5,
    max_iter = 600L,
    tol = 1e-6,
    lambda = 0,
    p_homo = 0.5,
    diag = 0.90,
    off = 0.10,
    pmin = 1e-3,
    base_level = 0.25,
    contrast = -2.25,
    symmetric = TRUE,
    save_large_matrices_threshold = 1500L,
    mc_samples_full = 200000L,
    mc_samples_missing = 200000L,
    mc_samples_low = 200000L,
    mc_samples_observed = 200000L,
    init_power_iter = 2L,
    init_oversample = 2L,
    init_jitter = 1e-3,
    save_loss_history = TRUE,
    log_every = 50L,
    eta_decay = 0.5,
    min_eta = 1e-8,
    max_backtracks = 8L,
    loss_increase_tolerance = 1.000001,
    clip_upper = 1.0,
    grid_n_list = c(500L, 5000L),
    grid_p_list = numeric(0L),
    grid_off_list = c(0.3, 0.2, 0.1, 0.05),
    grid_seeds_small = 2025L:2029L,
    grid_k_list = c(2L, 4L),
    grid_B_mode_list = c("diag_off", "random_sym"),
    grid_diag_list = 0.9,
    grid_B_jitter = 0.05,
    grid_B_seed_offset = 10000L,
    k = 2L,
    B_mode = "diag_off",
    B_jitter = 0.05,
    q_low = 0.20
  )
}

synthetic2_mode_settings <- function(mode) {
  if (identical(mode, "sanity")) {
    return(list(
      n_values = 320L,
      seeds = 2025L,
      eta = NULL
    ))
  }

  if (identical(mode, "large")) {
    return(list(
      n_values = c(320L, 640L),
      seeds = c(2025L, 2026L),
      eta = NULL
    ))
  }

  if (identical(mode, "mega")) {
    return(list(
      n_values = 5000L,
      seeds = 2025L,
      eta = "mega_eta"
    ))
  }

  if (identical(mode, "grid")) {
    return(list(
      n_values = NULL,
      seeds = NULL,
      eta = NULL
    ))
  }

  stop(sprintf("Unsupported mode: %s", mode))
}

synthetic2_parse_cli <- function(args) {
  parsed <- list()
  index <- 1L

  while (index <= length(args)) {
    key <- args[[index]]

    if (!startsWith(key, "--")) {
      stop(sprintf("Unexpected argument: %s", key))
    }

    key <- substring(key, 3L)
    if (index == length(args) || startsWith(args[[index + 1L]], "--")) {
      parsed[[key]] <- TRUE
      index <- index + 1L
      next
    }

    parsed[[key]] <- args[[index + 1L]]
    index <- index + 2L
  }

  parsed
}

synthetic2_parse_scalar <- function(value, template) {
  if (is.logical(template)) {
    if (isTRUE(value) || identical(value, FALSE)) {
      return(as.logical(value))
    }
    return(tolower(as.character(value)) %in% c("true", "1", "yes", "y"))
  }

  if (is.integer(template)) {
    return(as.integer(value))
  }

  if (is.numeric(template)) {
    return(as.numeric(value))
  }

  as.character(value)
}

synthetic2_parse_vector <- function(value, template) {
  pieces <- strsplit(as.character(value), ",", fixed = TRUE)[[1L]]
  pieces <- trimws(pieces)
  pieces <- pieces[nzchar(pieces)]

  if (!length(pieces)) {
    return(template[0L])
  }

  if (is.integer(template)) {
    return(as.integer(pieces))
  }

  if (is.numeric(template)) {
    return(as.numeric(pieces))
  }

  if (is.logical(template)) {
    return(tolower(pieces) %in% c("true", "1", "yes", "y"))
  }

  pieces
}

synthetic2_apply_overrides <- function(config, overrides) {
  if (!length(overrides)) {
    return(config)
  }

  normalized <- overrides
  if (!is.null(normalized$name) && is.null(normalized$output_name)) {
    normalized$output_name <- normalized$name
    normalized$name <- NULL
  }

  for (key in names(normalized)) {
    if (!key %in% names(config)) {
      if (key %in% c("n", "n_values")) {
        config$n_values <- synthetic2_parse_vector(normalized[[key]], integer())
        next
      }
      if (key %in% c("seed", "seeds")) {
        config$seeds <- synthetic2_parse_vector(normalized[[key]], integer())
        next
      }
      warning(sprintf("Ignoring unknown override '%s'.", key))
      next
    }

    template <- config[[key]]
    raw_value <- normalized[[key]]

    if (length(template) > 1L) {
      config[[key]] <- synthetic2_parse_vector(raw_value, template)
    } else {
      config[[key]] <- synthetic2_parse_scalar(raw_value, template)
    }
  }

  config
}

synthetic2_build_config <- function(args = commandArgs(trailingOnly = TRUE)) {
  overrides <- synthetic2_parse_cli(args)
  explicit_eta <- "eta" %in% names(overrides)
  explicit_k <- "k" %in% names(overrides)
  explicit_B_mode <- "B_mode" %in% names(overrides)
  explicit_B_jitter <- "B_jitter" %in% names(overrides)
  explicit_mc <- names(overrides) %in% c(
    "mc_samples_full",
    "mc_samples_missing",
    "mc_samples_low",
    "mc_samples_observed"
  )
  config <- synthetic2_default_config()
  config <- synthetic2_apply_overrides(config, overrides)

  if (is.null(config$mode) || !nzchar(config$mode)) {
    config$mode <- "sanity"
  }

  mode_settings <- synthetic2_mode_settings(config$mode)

  if (is.null(config$n_values)) {
    config$n_values <- as.integer(mode_settings$n_values)
  }

  if (is.null(config$seeds)) {
    config$seeds <- as.integer(mode_settings$seeds)
  }

  if (!explicit_eta && !is.null(mode_settings$eta) && identical(config$eta, synthetic2_default_config()$eta)) {
    config$eta <- config[[mode_settings$eta]]
  }

  config$n_values <- as.integer(config$n_values)
  config$seeds <- as.integer(config$seeds)
  config$r <- as.integer(config$r)
  config$max_iter <- as.integer(config$max_iter)
  config$log_every <- as.integer(config$log_every)
  config$save_large_matrices_threshold <- as.integer(config$save_large_matrices_threshold)
  config$grid_n_list <- as.integer(config$grid_n_list)
  config$grid_p_list <- as.numeric(config$grid_p_list)
  config$grid_off_list <- as.numeric(config$grid_off_list)
  config$grid_seeds_small <- as.integer(config$grid_seeds_small)
  config$grid_k_list <- as.integer(config$grid_k_list)
  config$grid_diag_list <- as.numeric(config$grid_diag_list)
  config$grid_B_mode_list <- as.character(config$grid_B_mode_list)
  config$grid_B_jitter <- as.numeric(config$grid_B_jitter)
  config$grid_B_seed_offset <- as.integer(config$grid_B_seed_offset)
  config$k <- as.integer(config$k)
  config$B_mode <- as.character(config$B_mode)
  config$B_jitter <- as.numeric(config$B_jitter)
  config$q_low <- as.numeric(config$q_low)
  config$mc_samples_full <- as.integer(config$mc_samples_full)
  config$mc_samples_missing <- as.integer(config$mc_samples_missing)
  config$mc_samples_low <- as.integer(config$mc_samples_low)
  config$mc_samples_observed <- as.integer(config$mc_samples_observed)

  if (identical(config$mode, "grid") && !any(explicit_mc)) {
    config$mc_samples_full <- 50000L
    config$mc_samples_missing <- 50000L
    config$mc_samples_low <- 50000L
    config$mc_samples_observed <- 50000L
  }

  if (identical(config$mode, "grid")) {
    if (explicit_k && !"grid_k_list" %in% names(overrides)) {
      config$grid_k_list <- config$k
    }
    if (explicit_B_mode && !"grid_B_mode_list" %in% names(overrides)) {
      config$grid_B_mode_list <- config$B_mode
    }
    if (explicit_B_jitter) {
      config$grid_B_jitter <- config$B_jitter
    }
  }

  config
}

synthetic2_build_standard_run_grid <- function(config) {
  grid <- expand.grid(
    n = config$n_values,
    seed = config$seeds,
    truth_case = config$truth_cases,
    algorithm = config$algorithms,
    stringsAsFactors = FALSE
  )

  grid$p <- ifelse(grid$truth_case == "homogeneous", config$p_homo, NA_real_)
  grid$k <- ifelse(grid$truth_case == "heterogeneous", config$k, NA_integer_)
  grid$diag <- ifelse(grid$truth_case == "heterogeneous", config$diag, NA_real_)
  grid$off <- ifelse(grid$truth_case == "heterogeneous", config$off, NA_real_)
  grid$B_mode <- ifelse(grid$truth_case == "heterogeneous", config$B_mode, NA_character_)
  grid$B_jitter <- ifelse(grid$truth_case == "heterogeneous", config$B_jitter, NA_real_)
  grid$B_seed <- ifelse(
    grid$truth_case == "heterogeneous" & grid$B_mode == "random_sym",
    config$grid_B_seed_offset + grid$seed + 1000L * grid$k + as.integer(round(grid$off * 100)),
    NA_integer_
  )
  grid$sweep_type <- "default"
  grid$sweep_value <- NA_real_
  grid$low_prob_definition <- ifelse(grid$truth_case == "heterogeneous", "bottom_quantile", NA_character_)
  grid$q_low <- ifelse(grid$truth_case == "heterogeneous", config$q_low, NA_real_)
  grid
}

synthetic2_build_grid_mode_run_grid <- function(config) {
  heterogeneous_grid <- expand.grid(
    n = config$grid_n_list,
    k = config$grid_k_list,
    diag = config$grid_diag_list,
    off = config$grid_off_list,
    B_mode = config$grid_B_mode_list,
    seed = config$grid_seeds_small,
    algorithm = config$algorithm_list,
    stringsAsFactors = FALSE
  )
  heterogeneous_grid$truth_case <- "heterogeneous"
  heterogeneous_grid$p <- NA_real_
  heterogeneous_grid$B_jitter <- config$grid_B_jitter
  heterogeneous_grid$B_seed <- ifelse(
    heterogeneous_grid$B_mode == "random_sym",
    config$grid_B_seed_offset +
      heterogeneous_grid$seed +
      1000L * heterogeneous_grid$k +
      100L * as.integer(round(heterogeneous_grid$diag * 100)) +
      as.integer(round(heterogeneous_grid$off * 100)),
    NA_integer_
  )
  heterogeneous_grid$sweep_type <- "off"
  heterogeneous_grid$sweep_value <- heterogeneous_grid$off
  heterogeneous_grid$low_prob_definition <- "bottom_quantile"
  heterogeneous_grid$q_low <- config$q_low

  bind_cols <- c(
    "n", "seed", "truth_case", "algorithm", "p", "k", "diag", "off",
    "B_mode", "B_jitter", "B_seed", "sweep_type", "sweep_value",
    "low_prob_definition", "q_low"
  )

  run_grid <- heterogeneous_grid[, bind_cols, drop = FALSE]

  if (length(config$grid_p_list) > 0L) {
    homogeneous_grid <- expand.grid(
      n = config$grid_n_list,
      p = config$grid_p_list,
      seed = config$grid_seeds_small,
      algorithm = config$algorithm_list,
      stringsAsFactors = FALSE
    )
    homogeneous_grid$truth_case <- "homogeneous"
    homogeneous_grid$k <- NA_integer_
    homogeneous_grid$diag <- NA_real_
    homogeneous_grid$off <- NA_real_
    homogeneous_grid$B_mode <- NA_character_
    homogeneous_grid$B_jitter <- NA_real_
    homogeneous_grid$B_seed <- NA_integer_
    homogeneous_grid$sweep_type <- "p"
    homogeneous_grid$sweep_value <- homogeneous_grid$p
    homogeneous_grid$low_prob_definition <- NA_character_
    homogeneous_grid$q_low <- NA_real_

    run_grid <- rbind(
      run_grid,
      homogeneous_grid[, bind_cols, drop = FALSE]
    )
  }

  run_grid
}

synthetic2_build_run_grid <- function(config) {
  if (identical(config$mode, "grid")) {
    return(synthetic2_build_grid_mode_run_grid(config))
  }

  synthetic2_build_standard_run_grid(config)
}
