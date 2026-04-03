# Homogeneous spectral estimation
P_hat_matrix <- matrix(p_hat, nrow = dim(M_obs)[1], ncol = dim(M_obs)[2])

# Ensure P_hat_matrix is between 0 and 1
P_hat_matrix[P_hat_matrix > 1] <- 1
P_hat_matrix[P_hat_matrix < 0] <- 0

# Avoid division by zero
P_hat_matrix[P_hat_matrix == 0] <- 0.05 # set a small number to avoid division by zero

# Compute the inverse square root of P_hat_matrix
sqrt_P_appro_circ_inv <- sqrt(1/P_hat_matrix)