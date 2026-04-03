# This script initializes the X and Y matrices

svd_result<- svd(sqrt_P_appro_circ_inv * A * M_obs)

svd_Sigma<-svd_result$d
svd_U<-svd_result$u
svd_V<-svd_result$v


Sigma_hat <- diag(svd_Sigma[1:r],r,r)
U_hat <- svd_U[,1:r]
V_hat <- svd_V[,1:r]

U_hat <- matrix(U_hat, ncol = r)  # Ensure U_hat is a matrix
V_hat <- matrix(V_hat, ncol = r)  # Ensure V_hat is a matrix

ini_X<- U_hat %*% sqrt(Sigma_hat)
ini_Y<- V_hat %*% sqrt(Sigma_hat)