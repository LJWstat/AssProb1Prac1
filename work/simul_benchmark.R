library(microbenchmark)

set.seed(1)
n = 300
X = matrix(rnorm(n), ncol = 1)
y = sin(2 * pi * X) + rnorm(n, 0, 0.1)

# R version
fit_R <- function() krr_fit(X, y)

# Rcpp version
fit_Cpp <- function() krr_fit_cpp(X, y, rho = 1, lambda = 1e-4)

microbenchmark(
  R = fit_R(),
  Rcpp = fit_Cpp(),
  times = 20
)
