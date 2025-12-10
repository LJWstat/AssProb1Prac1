#' Fit Kernel Ridge Regression model
#'
#' This function fits a Kernel Ridge Regression (KRR) model using
#' a Gaussian kernel.
#'
#' @param X Matrix of input covariates (n x d)
#' @param y Response vector of length n
#' @param rho Kernel scale parameter
#' @param lambda Regularization parameter
#'
#' @return An object of class \code{"krr"} containing fitted coefficients,
#'         fitted values, training data, and kernel parameters.
#' @examples
#' X = matrix(runif(100, -1, 1), ncol = 1)
#' y = sin(2*pi*X) + rnorm(100, 0, 0.1)
#' model = krr_fit(X, y, rho = 1, lambda = 1e-4)
#' @export
krr_fit = function(X, y, rho = 1, lambda = 1e-4){   # KRR 모델 적합 함수. 입력은 X(설명변수), y(반응변수), rho(커널 파라미터), lambda(정칙화 파라미터).

  n = nrow(X)                                       # 데이터 개수 n을 계산 (커널행렬 크기 결정)

  K = matrix(0, n, n)                               # n×n 크기의 커널행렬 K를 0으로 초기화

  for (i in 1:n)                                    # 모든 (i, j) 쌍에 대해
    for (j in 1:n)
      K[i, j] = exp(-rho * sum((X[i, ] - X[j, ])^2))# Gaussian kernel 계산: exp(-ρ‖Xi − Xj‖²)

  coef_hat = solve(K + lambda * diag(n), y)         # (K + λI)^{-1} y  → KRR의 닫힌형 해(closed-form solution)

  result = list(                                     # KRR 모델 결과를 리스트로 정리해 객체로 저장
    coefficients = coef_hat,                         # 추정된 계수 α 저장
    fitted_values = K %*% coef_hat,                 # fitted_values = K %*% α
    rho = rho,                                       # 사용된 rho 저장
    X = X,                                           # 훈련 데이터 저장 (추후 predict에서 사용)
    y = y                                            # 원본 반응변수 저장
  )

  class(result) = "krr"                              # result 객체에 "krr" 클래스 부여 → KRR용 S3 객체 생성

  return(result)                                     # S3 객체 반환
}

