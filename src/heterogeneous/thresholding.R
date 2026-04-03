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

M_obs <- rating_matrix # selecrt the full matrix
#M_obs <- rating_matrix_dense # select the a subset of the matrix
A <- ifelse(!is.na(M_obs), 1, 0)  # 1=observed,0=NA 


# Conducting SVD on A
svd_result_A<- svd(A)

svd_Sigma_A<-svd_result_A$d
svd_U_A<-svd_result_A$u
svd_V_A<-svd_result_A$v

r_values <- 1:10  


threshold_stats <- data.frame(
  r = integer(),
  greater_than_1 = integer(),
  less_than_0 = integer(),
  equal_to_0 = integer(),
  total_thresholded = integer(),
  greater_than_1_pct = numeric(),
  less_than_0_pct = numeric(),
  equal_to_0_pct = numeric(),
  total_thresholded_pct = numeric(),
  stringsAsFactors = FALSE
)

for (r in r_values) {
  Sigma_hat_A <- diag(svd_Sigma_A[1:r], r, r)
  U_hat_A <- svd_U_A[, 1:r]
  V_hat_A <- svd_V_A[, 1:r]
  
  U_hat_A <- matrix(U_hat_A, ncol = r)
  V_hat_A <- matrix(V_hat_A, ncol = r)
  
  P_appro <- U_hat_A %*% Sigma_hat_A %*% t(V_hat_A)
  

  count_greater_than_1 <- sum(P_appro > 1)
  count_less_than_0 <- sum(P_appro < 0)
  P_appro[P_appro > 1] <- 1
  P_appro[P_appro < 0] <- 0
  count_equal_to_0 <- sum(P_appro == 0)
  P_appro[P_appro == 0] <- 0.05
  
  total_thresholded <- count_greater_than_1 + count_less_than_0 + count_equal_to_0
  total_elements <- length(P_appro)
  

  threshold_stats <- rbind(
    threshold_stats,
    data.frame(
      r = r,
      greater_than_1 = count_greater_than_1,
      less_than_0 = count_less_than_0,
      equal_to_0 = count_equal_to_0,
      total_thresholded = total_thresholded,
      greater_than_1_pct = count_greater_than_1 / total_elements,
      less_than_0_pct = count_less_than_0 / total_elements,
      equal_to_0_pct = count_equal_to_0 / total_elements,
      total_thresholded_pct = total_thresholded / total_elements
    )
  )
}


threshold_stats[, grepl("_pct$", names(threshold_stats))] <-
  round(threshold_stats[, grepl("_pct$", names(threshold_stats))] * 100, 2)


threshold_stats_count <- threshold_stats[, c("r", "greater_than_1", "less_than_0", "equal_to_0", "total_thresholded")]
threshold_stats_pct <- threshold_stats[, c("r", "greater_than_1_pct", "less_than_0_pct", "equal_to_0_pct", "total_thresholded_pct")]


cat("\n Thresholding Counts Table:\n")
print(threshold_stats_count)

cat("\n Thresholding Percentage Table (%):\n")
print(threshold_stats_pct)
