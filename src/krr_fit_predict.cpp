#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericMatrix kernel_matrix_cpp(NumericMatrix X1, NumericMatrix X2, double rho) {
  int n1 = X1.nrow();
  int n2 = X2.nrow();
  int d = X1.ncol();

  NumericMatrix K(n1, n2);

  for (int i = 0; i < n1; i++) {
    for (int j = 0; j < n2; j++) {

      double dist2 = 0.0;
      for (int k = 0; k < d; k++) {
        double diff = X1(i,k) - X2(j,k);
        dist2 += diff * diff;
      }

      K(i,j) = exp(-rho * dist2);
    }
  }
  return K;
}

// [[Rcpp::export]]
NumericVector krr_fit_cpp(NumericMatrix X, NumericVector y,
                          double rho, double lambda) {

  int n = X.nrow();

  // Compute kernel matrix
  NumericMatrix K = kernel_matrix_cpp(X, X, rho);

  // Add lambda * I
  for (int i = 0; i < n; i++) {
    K(i,i) = K(i,i) + lambda;
  }

  // Solve (K + λI) α = y
  Environment base("package:base");
  Function solve = base["solve"];

  NumericVector alpha = solve(K, y);
  return alpha;
}

// [[Rcpp::export]]
NumericVector krr_predict_cpp(NumericMatrix X_train,
                              NumericMatrix X_new,
                              NumericVector alpha,
                              double rho) {

  NumericMatrix K_new = kernel_matrix_cpp(X_new, X_train, rho);
  NumericVector preds = K_new * alpha;   // matrix-vector product
  return preds;
}


/*** R
# ===========================
# Example: KRR with Rcpp
# ===========================

set.seed(1)

# Training data
X <- matrix(runif(200, -1, 1), ncol = 1)
y <- sin(2 * pi * X) + rnorm(200, sd = 0.1)

rho <- 1
lambda <- 1e-4

# 1) Fit model (compute α)
alpha <- krr_fit_cpp(X, y, rho, lambda)

# 2) Predict on training points
fitted <- krr_predict_cpp(X, X, alpha, rho)

# 3) Predict on new points
X_new <- matrix(seq(-1, 1, length.out = 200), ncol = 1)
preds <- krr_predict_cpp(X, X_new, alpha, rho)

# Plot
plot(X, y, pch = 20, col = "gray", main = "KRR (Rcpp) Example")
lines(X_new, preds, col = "blue", lwd = 2)
*/


