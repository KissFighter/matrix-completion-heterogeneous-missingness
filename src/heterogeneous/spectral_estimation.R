# $P$ is equal to $\hat U \hat \Sigma \hat V^T$
P_appro<- U_hat_A %*% Sigma_hat_A %*% t(V_hat_A)
# make sure the entries of P are between 0 and 1
P_appro[P_appro > 1] <- 1
P_appro[P_appro < 0] <- 0
# make sure the entries of P are not equal to 0
P_appro[P_appro == 0] <- 0.05 # set a small number to avoid division by zero


sqrt_P_appro_circ_inv <- sqrt(1/P_appro)