#include <RcppArmadillo.h>
#include <chrono>
// [[Rcpp::depends(RcppArmadillo)]]

// [[Rcpp::export]]
Rcpp::List gradient_descent_rcpp(arma::mat X_t, arma::mat Y_t,
                                 const arma::mat& A,
                                 const arma::mat& M_obs,
                                 const arma::mat& sqrt_P_appro_circ_inv,
                                 double eta, int max_iter,
                                 double tol = 0.1, double grad_threshold = 0.1,
                                 int progress_every = 500) {
  auto start_time = std::chrono::steady_clock::now();
  
  int m = X_t.n_rows;
  int n = Y_t.n_rows;
  int r = X_t.n_cols;
  
  arma::vec losses(max_iter, arma::fill::zeros);
  arma::vec grad_X_norms(max_iter, arma::fill::zeros);
  arma::vec grad_Y_norms(max_iter, arma::fill::zeros);
  
  for (int iter = 0; iter < max_iter; iter++) {
    arma::mat M_hat = X_t * Y_t.t();
    arma::mat diff = sqrt_P_appro_circ_inv % A % (M_hat - M_obs);
    
    arma::mat grad_X = diff * Y_t;
    arma::mat grad_Y = diff.t() * X_t;
    
    grad_X_norms(iter) = arma::norm(grad_X, "fro");
    grad_Y_norms(iter) = arma::norm(grad_Y, "fro");

    // Check for NaN in gradients
    if (std::isnan(grad_X_norms(iter)) || std::isnan(grad_Y_norms(iter)) ||
        std::isinf(grad_X_norms(iter)) || std::isinf(grad_Y_norms(iter))) {
      auto end_time = std::chrono::steady_clock::now();
      double runtime_seconds = std::chrono::duration<double>(end_time - start_time).count();
      Rcpp::Rcout << "Gradient exploded to NaN at iteration " << (iter + 1) << ". Stopping." << std::endl;
      return Rcpp::List::create(
        Rcpp::Named("X") = X_t,
        Rcpp::Named("Y") = Y_t,
        Rcpp::Named("final_loss") = NA_REAL,
        Rcpp::Named("loss_history") = losses.head(iter + 1),
        Rcpp::Named("grad_X_norms") = grad_X_norms.head(iter + 1),
        Rcpp::Named("grad_Y_norms") = grad_Y_norms.head(iter + 1),
        Rcpp::Named("converged_iter") = iter + 1,
        Rcpp::Named("message") = "Invalid gradient detected",
        Rcpp::Named("runtime_seconds") = runtime_seconds
      );
    }
    
    X_t -= eta * grad_X;
    Y_t -= eta * grad_Y;
    
    arma::mat M_hat_new = X_t * Y_t.t();
    arma::mat diff_new = sqrt_P_appro_circ_inv % A % (M_hat_new - M_obs);
    losses(iter) = arma::accu(arma::square(diff_new)) / 2.0;

    if (std::isnan(losses(iter)) || std::isinf(losses(iter))) {
      auto end_time = std::chrono::steady_clock::now();
      double runtime_seconds = std::chrono::duration<double>(end_time - start_time).count();
      Rcpp::Rcout << "Loss became invalid at iteration " << (iter + 1) << ". Stopping." << std::endl;
      return Rcpp::List::create(
        Rcpp::Named("X") = X_t,
        Rcpp::Named("Y") = Y_t,
        Rcpp::Named("final_loss") = NA_REAL,
        Rcpp::Named("loss_history") = losses.head(iter + 1),
        Rcpp::Named("grad_X_norms") = grad_X_norms.head(iter + 1),
        Rcpp::Named("grad_Y_norms") = grad_Y_norms.head(iter + 1),
        Rcpp::Named("converged_iter") = iter + 1,
        Rcpp::Named("message") = "Invalid loss detected",
        Rcpp::Named("runtime_seconds") = runtime_seconds
      );
    }
    
    if (progress_every > 0 && (iter + 1) % progress_every == 0) {
      Rcpp::Rcout << "Iteration " << (iter + 1)
                  << ": Loss = " << losses(iter)
                  << ", ||grad_X||_F = " << grad_X_norms(iter)
                  << ", ||grad_Y||_F = " << grad_Y_norms(iter) << std::endl;
    }
    
    if (!std::isnan(losses(iter)) &&
        (losses(iter) < tol ||
        (grad_X_norms(iter) < grad_threshold && grad_Y_norms(iter) < grad_threshold))) {
      auto end_time = std::chrono::steady_clock::now();
      double runtime_seconds = std::chrono::duration<double>(end_time - start_time).count();
      Rcpp::Rcout << "Converged at iteration " << (iter + 1)
                  << ": Loss = " << losses(iter)
                  << ", ||grad_X||_F = " << grad_X_norms(iter)
                  << ", ||grad_Y||_F = " << grad_Y_norms(iter) << std::endl;
      
      return Rcpp::List::create(
        Rcpp::Named("X") = X_t,
        Rcpp::Named("Y") = Y_t,
        Rcpp::Named("final_loss") = losses(iter),
        Rcpp::Named("loss_history") = losses.head(iter + 1),
        Rcpp::Named("grad_X_norms") = grad_X_norms.head(iter + 1),
        Rcpp::Named("grad_Y_norms") = grad_Y_norms.head(iter + 1),
        Rcpp::Named("converged_iter") = iter + 1,
        Rcpp::Named("runtime_seconds") = runtime_seconds
      );
    }
  }

  auto end_time = std::chrono::steady_clock::now();
  double runtime_seconds = std::chrono::duration<double>(end_time - start_time).count();
  
  return Rcpp::List::create(
    Rcpp::Named("X") = X_t,
    Rcpp::Named("Y") = Y_t,
    Rcpp::Named("final_loss") = losses(max_iter - 1),
    Rcpp::Named("loss_history") = losses,
    Rcpp::Named("grad_X_norms") = grad_X_norms,
    Rcpp::Named("grad_Y_norms") = grad_Y_norms,
    Rcpp::Named("converged_iter") = max_iter,
    Rcpp::Named("runtime_seconds") = runtime_seconds
  );
}
