######### Heterogeneous ##########
##################################
##################################

####################################################################
################## data preprocessing and loading ##################
####################################################################
get_script_dir <- function() {
  frame_files <- unlist(lapply(sys.frames(), function(frame) {
    ofile <- frame$ofile
    if (is.null(ofile)) {
      return(character(0))
    }
    as.character(ofile)
  }), use.names = FALSE)
  frame_files <- frame_files[nzchar(frame_files)]
  if (length(frame_files) > 0) {
    return(dirname(normalizePath(tail(frame_files, 1), mustWork = FALSE)))
  }

  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    context_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(context_path)) {
      return(dirname(context_path))
    }
  }

  normalizePath(getwd())
}

script_dir <- get_script_dir()
setwd(script_dir)
source(file.path("..", "utils", "paths.R"))
repo_root <- mc_find_project_root(script_dir)
source(file.path(repo_root, "src", "common", "data_preprocessing.R"))

####################################################################
################### Load the data and preprocess ###################
####################################################################
dataset_scope <- tolower(trimws(Sys.getenv("MC_ML100K_SCOPE", "subset")))
if (!(dataset_scope %in% c("subset", "full"))) {
  stop("Unsupported MC_ML100K_SCOPE: ", dataset_scope, ". Use 'subset' or 'full'.")
}

if (dataset_scope == "full") {
  M_obs <- rating_matrix
  output_prefix <- "data_hetero_full"
} else {
  M_obs <- rating_matrix_dense
  output_prefix <- "data_hetero"
}

cat("MovieLens scope:", dataset_scope, "\n")
A <- ifelse(!is.na(M_obs), 1, 0)  # 1=observed,0=NA 
M_obs[is.na(M_obs)] <- 0 # fill the NA with 0

# print the dim of M_obs
cat("Dimension of M_obs:", dim(M_obs), "\n")

####################################################################
#################### Estimate matrix P #############################
####################################################################
setwd(script_dir)
source(file.path(repo_root, "src", "common", "rank_estimation.R"))
# Conducting SVD on A
svd_result_A<- svd(A)
svd_Sigma_A<-svd_result_A$d
svd_U_A<-svd_result_A$u
svd_V_A<-svd_result_A$v

# save the plot in the current directory
png("rank_estimation(for P).png", width = 800, height = 600)
k <- getElbows(svd_result_A$d[1:100],n=2,plot = TRUE)[1]
# k <- getElbows(svd_result_A$d$d,n=1)
k <- 3
k_override <- Sys.getenv("MC_K_OVERRIDE", "")
if (nzchar(k_override)) k <- as.integer(k_override)
cat("Estimated rank k:", k, "\n")
grid()
dev.off()

Sigma_hat_A <- diag(svd_Sigma_A[1:k], k, k)
U_hat_A <- svd_U_A[,1:k]
V_hat_A <- svd_V_A[,1:k]
U_hat_A <- matrix(U_hat_A, ncol = k)  
V_hat_A <- matrix(V_hat_A, ncol = k)  

# get the P_appro
source(file.path(script_dir, "spectral_estimation.R"))


####################################################################
################### Initialization of X and Y ######################
####################################################################
svd_M_obs<- svd(M_obs)
# save the plot in the current directory
png("rank_estimation(for initialization).png", width = 800, height = 600)
r <- getElbows(svd_M_obs$d[1:100],n=2,plot = TRUE)[1]
# r <- getElbows(svd_M_obs$d,n=1)
r <- 3
r_override <- Sys.getenv("MC_R_OVERRIDE", "")
if (nzchar(r_override)) r <- as.integer(r_override)
cat("Estimated rank r:", r, "\n")
grid()
dev.off()

# initialize X and Y
source(file.path(repo_root, "src", "common", "initialization.R"))

####################################################################
################# Gradient Descent for P_appro #####################
####################################################################
library(Rcpp)
library(RcppArmadillo)

Sys.setenv("LDFLAGS" = "-L/opt/homebrew/lib")
Sys.setenv("CPPFLAGS" = "-I/opt/homebrew/include")
Sys.setenv("PKG_LIBS" = "-L/opt/homebrew/lib -lgfortran")

Rcpp::sourceCpp(file.path(repo_root, "src", "common", "gradient_descent_rcpp.cpp"))

# For sub matrix 
eta <- 1e-4 
max_iter <- 5000000
tol <- 0.1
grad_threshold <- 1

eta_override <- Sys.getenv("MC_ETA_OVERRIDE", "")
if (nzchar(eta_override)) eta <- as.numeric(eta_override)

max_iter_override <- Sys.getenv("MC_MAX_ITER_OVERRIDE", "")
if (nzchar(max_iter_override)) max_iter <- as.integer(max_iter_override)

tol_override <- Sys.getenv("MC_TOL_OVERRIDE", "")
if (nzchar(tol_override)) tol <- as.numeric(tol_override)

grad_threshold_override <- Sys.getenv("MC_GRAD_THRESHOLD_OVERRIDE", "")
if (nzchar(grad_threshold_override)) grad_threshold <- as.numeric(grad_threshold_override)

# Check if this trial has been trained before (checkpoint detection)
parent_dir <- file.path(repo_root, "results", "ml100k", "heterogeneous")
folder_name <- sprintf("%s(r=%d,k=%d)", output_prefix, r, k)
folder_path <- file.path(parent_dir, folder_name)
checkpoint_file <- file.path(folder_path, "GD_hetero.RData")
requested_eta <- eta

# Initialize starting matrices and training info
resume_training <- FALSE
skip_training <- FALSE
initial_loss <- NA
starting_X <- ini_X
starting_Y <- ini_Y
previous_iterations <- 0

if (file.exists(checkpoint_file)) {
  cat("Found existing checkpoint for r =", r, ", k =", k, "\n")
  cat("Loading previous training state...\n")
  
  # Load previous results
  load(checkpoint_file)
  # Preserve runtime override for eta (load() restores checkpoint eta by default).
  eta <- requested_eta
  starting_X <- GD_hetero$X
  starting_Y <- GD_hetero$Y
  previous_iterations <- length(GD_hetero$loss_history)
  
  # Check if previous training already converged
  previous_final_loss <- if (is.null(GD_hetero$final_loss) || length(GD_hetero$final_loss) == 0) Inf else GD_hetero$final_loss
  previous_final_grad_X <- if (length(GD_hetero$grad_X_norms) > 0) tail(GD_hetero$grad_X_norms, 1) else Inf
  previous_final_grad_Y <- if (length(GD_hetero$grad_Y_norms) > 0) tail(GD_hetero$grad_Y_norms, 1) else Inf
  
  already_converged <- (previous_final_loss < tol) || 
                      (previous_final_grad_X < grad_threshold && previous_final_grad_Y < grad_threshold)
  
  if (already_converged) {
    cat("Previous training already converged (Loss:", previous_final_loss, 
        ", Gradients:", previous_final_grad_X, ",", previous_final_grad_Y, ")\n")
    cat("No additional training needed.\n")
    # Skip training - set flag to bypass gradient descent
    skip_training <- TRUE
  } else {
    cat("Previous training ran for", previous_iterations, "iterations but didn't converge\n")
    cat("Resuming training from previous state...\n")
    resume_training <- TRUE
  }
} else {
  cat("Starting new training for r =", r, ", k =", k, "\n")
  # Calculate initial loss
  initial_M_hat <- starting_X %*% t(starting_Y)
  initial_loss <- (1/2) * (norm(sqrt_P_appro_circ_inv * A * (initial_M_hat - M_obs), type = "F"))^2
}

# Only run training if not already converged
if (!skip_training) {
  # Chunked training with periodic checkpoints
  chunk_size <- 10000  # Save checkpoint every 10k iterations
  chunk_size_override <- Sys.getenv("MC_CHUNK_SIZE_OVERRIDE", "")
  if (nzchar(chunk_size_override)) chunk_size <- as.integer(chunk_size_override)
  max_chunks <- ceiling(max_iter / chunk_size)
  
  # Initialize for chunked training
  current_X <- starting_X
  current_Y <- starting_Y
  
  # Initialize history arrays - load existing CSV data if resuming training
  if (resume_training) {
    # Load existing CSV files to continue from where we left off
    existing_loss_file <- file.path(folder_path, "loss_history_hetero.csv")
    existing_grad_X_file <- file.path(folder_path, "grad_X_norms_hetero.csv")
    existing_grad_Y_file <- file.path(folder_path, "grad_Y_norms_hetero.csv")
    
    # Read existing data if files exist
    total_loss_history <- if (file.exists(existing_loss_file)) {
      read.csv(existing_loss_file, header = TRUE)[,1]
    } else {
      numeric(0)
    }
    
    total_grad_X_norms <- if (file.exists(existing_grad_X_file)) {
      read.csv(existing_grad_X_file, header = TRUE)[,1]
    } else {
      numeric(0)
    }
    
    total_grad_Y_norms <- if (file.exists(existing_grad_Y_file)) {
      read.csv(existing_grad_Y_file, header = TRUE)[,1]
    } else {
      numeric(0)
    }
    
    cat("Loaded existing CSV data:", length(total_loss_history), "iterations\n")
  } else {
    # First training session - start with empty arrays
    total_loss_history <- numeric(0)
    total_grad_X_norms <- numeric(0)
    total_grad_Y_norms <- numeric(0)
  }
  
  total_iterations <- previous_iterations
  total_runtime <- 0
  
  cat("Starting chunked training: max", max_chunks, "chunks of", chunk_size, "iterations each\n")
  
  for (chunk in 1:max_chunks) {
    cat("Chunk", chunk, "of", max_chunks, "...\n")
    
    # Run training chunk
    chunk_result <- gradient_descent_rcpp(
      X_t = current_X, Y_t = current_Y, A = A, M_obs = M_obs, sqrt_P_appro = sqrt_P_appro_circ_inv,
      eta = eta, max_iter = chunk_size, tol = tol, grad_threshold = grad_threshold)
    
    # Update current state
    current_X <- chunk_result$X
    current_Y <- chunk_result$Y
    
    # Accumulate training history
    total_loss_history <- c(total_loss_history, chunk_result$loss_history)
    total_grad_X_norms <- c(total_grad_X_norms, chunk_result$grad_X_norms)
    total_grad_Y_norms <- c(total_grad_Y_norms, chunk_result$grad_Y_norms)
    total_iterations <- total_iterations + length(chunk_result$loss_history)
    total_runtime <- total_runtime + chunk_result$runtime_seconds
    
    # Check for NaN/Inf values (gradient explosion)
    has_nan_chunk <- any(is.nan(chunk_result$grad_X_norms)) || 
                     any(is.nan(chunk_result$grad_Y_norms)) ||
                     any(is.infinite(chunk_result$grad_X_norms)) || 
                     any(is.infinite(chunk_result$grad_Y_norms)) ||
                     is.na(chunk_result$final_loss) || 
                     is.infinite(chunk_result$final_loss)
    
    if (has_nan_chunk) {
      cat("Chunk", chunk, "failed: Gradient explosion detected (NaN/Inf values)\n")
      cat("Training stopped - no checkpoint saved for corrupted results\n")
      # Exit training loop without saving
      break
    }
    
    # Check convergence after each chunk (only if no NaN)
    final_grad_X <- tail(chunk_result$grad_X_norms, 1)
    final_grad_Y <- tail(chunk_result$grad_Y_norms, 1)
    converged <- (chunk_result$final_loss < tol) || 
                (final_grad_X < grad_threshold && final_grad_Y < grad_threshold)
    
    cat("Chunk", chunk, "completed:", length(chunk_result$loss_history), "iterations,",
        "Loss:", chunk_result$final_loss, "\n")
    
    # Save checkpoint after each chunk (only if no NaN)
    checkpoint_GD_hetero <- list(
      X = current_X,
      Y = current_Y,
      final_loss = chunk_result$final_loss,
      loss_history = total_loss_history,
      grad_X_norms = total_grad_X_norms,
      grad_Y_norms = total_grad_Y_norms,
      runtime_seconds = total_runtime
    )
    
    # Create checkpoint directory and save
    if (!dir.exists(parent_dir)) dir.create(parent_dir, recursive = TRUE)
    if (!dir.exists(folder_path)) dir.create(folder_path)
    
    # Save CSV files during checkpoint (for interrupt protection)
    current_dir <- getwd()
    setwd(folder_path)
    write.csv(total_loss_history, file = "loss_history_hetero.csv", row.names = FALSE)
    write.csv(total_grad_X_norms, file = "grad_X_norms_hetero.csv", row.names = FALSE)
    write.csv(total_grad_Y_norms, file = "grad_Y_norms_hetero.csv", row.names = FALSE)
    setwd(current_dir)
    
    # Save with correct variable name for loading
    GD_hetero <- checkpoint_GD_hetero
    save(GD_hetero, P_appro, r, k, eta, file = file.path(folder_path, "GD_hetero.RData"))
    cat("Checkpoint saved after chunk", chunk, "(including CSV files)\n")
    
    # Break if converged
    if (converged) {
      cat("Training converged after chunk", chunk, "!\n")
      break
    }
  }
  
  # Create final result
  GD_hetero <- list(
    X = current_X,
    Y = current_Y,
    final_loss = tail(total_loss_history, 1),
    loss_history = total_loss_history,
    grad_X_norms = total_grad_X_norms,
    grad_Y_norms = total_grad_Y_norms,
    runtime_seconds = total_runtime
  )
  
} else {
  # Use existing converged results from checkpoint
  GD_hetero <- list(
    X = starting_X,
    Y = starting_Y,
    final_loss = previous_final_loss,
    loss_history = numeric(0),  # Empty since no new training
    grad_X_norms = numeric(0),
    grad_Y_norms = numeric(0),
    runtime_seconds = 0
  )
}

# Check if gradients contain NaN
has_nan <- any(is.nan(GD_hetero$grad_X_norms)) || any(is.nan(GD_hetero$grad_Y_norms))

if (!has_nan) {
  # Calculate iterations completed first
  iterations_completed <- length(GD_hetero$loss_history)
  
  # Check if already converged and no new iterations
  if (iterations_completed == 0) {
    cat("Training already converged. No additional iterations needed.\n")
    # Don't save anything new, just exit
  } else {
    # Create a folder under heterogeneous output root to save the data
    parent_dir <- file.path(repo_root, "results", "ml100k", "heterogeneous")
    if (!dir.exists(parent_dir)) {
      dir.create(parent_dir)
    }
    
    folder_name <- sprintf("%s(r=%d,k=%d)", output_prefix, r, k)
    folder_path <- file.path(parent_dir, folder_name)
    
    if (!dir.exists(folder_path)) {
      dir.create(folder_path)
    }
    setwd(folder_path)
  
  # Save all the data in the current directory
  write.csv(GD_hetero$X %*% t(GD_hetero$Y), file = "final_matrix_hetero.csv", row.names = FALSE)
  
  # For final CSV save, use the complete accumulated data from GD_hetero
  # (CSV files are already updated during checkpoints with complete history)
  # No need to combine again - that would cause duplication
  write.csv(GD_hetero$loss_history, file = "loss_history_hetero.csv", row.names = FALSE)
  write.csv(GD_hetero$grad_X_norms, file = "grad_X_norms_hetero.csv", row.names = FALSE)
  write.csv(GD_hetero$grad_Y_norms, file = "grad_Y_norms_hetero.csv", row.names = FALSE)
  
  # Calculate additional metrics
  completed_matrix <- GD_hetero$X %*% t(GD_hetero$Y)
  # Use the actual length of accumulated history (which is the true total)
  total_iterations <- length(GD_hetero$loss_history)
  
  # Safe extraction of final_loss
  final_loss <- if (is.null(GD_hetero$final_loss) || length(GD_hetero$final_loss) == 0) 0 else GD_hetero$final_loss
  
  # Determine convergence reason and training status
  convergence_reason <- if (iterations_completed < max_iter) {
    if (final_loss < tol) "tolerance" else "gradient_threshold"
  } else "max_iterations"
  
  # Training status indicator
  training_status <- if (convergence_reason == "max_iterations") {
    "UNFINISHED - Continue training needed"
  } else {
    "COMPLETED - Training converged"
  }
  
  # Safe extraction of final gradient norms
  final_grad_X_norm <- if (length(GD_hetero$grad_X_norms) > 0) tail(GD_hetero$grad_X_norms, 1) else NA
  final_grad_Y_norm <- if (length(GD_hetero$grad_Y_norms) > 0) tail(GD_hetero$grad_Y_norms, 1) else NA
  
  # Save essential hyperparameters
  # Use the first loss from history if resuming training, otherwise use calculated initial_loss
  effective_initial_loss <- if (resume_training && length(GD_hetero$loss_history) > 0) {
    GD_hetero$loss_history[1]
  } else {
    initial_loss
  }
  
  hyperparams <- data.frame(
    training_status = training_status,
    r = r, k = k, eta = eta, 
    max_iter = max_iter, tol = tol, grad_threshold = grad_threshold,
    initial_loss = effective_initial_loss,
    final_loss = final_loss,
    total_iterations = total_iterations,
    final_grad_X_norm = final_grad_X_norm,
    final_grad_Y_norm = final_grad_Y_norm,
    convergence_reason = convergence_reason,
    stringsAsFactors = FALSE
  )
  write.csv(hyperparams, file = "hyperparameters_hetero.csv", row.names = FALSE)
  
  # Note: For RData checkpoints, loss histories are already combined during training
  # But CSV files need special handling for continuation training
  
  save(GD_hetero, P_appro, r, k, eta, file = "GD_hetero.RData")
  }
} else {
  message("Detected NaN in gradients. Skipping save step.")
}
