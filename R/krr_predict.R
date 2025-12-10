#' Predict method for Kernel Ridge Regression
#'
#' Compute predicted responses for new data using a fitted KRR model.
#'
#' @param object A fitted object of class \code{"krr"}.
#' @param newdata A matrix of new covariate values.
#' @param ... Additional arguments (currently ignored).
#'
#' @return A numeric vector of predicted values.
#' @examples
#' X = matrix(runif(100, -1, 1), ncol = 1)
#' y = sin(2*pi*X) + rnorm(100, 0, 0.1)
#' model = krr_fit(X, y)
#' X_new = matrix(seq(-1, 1, length.out = 50), ncol = 1)
#' preds = predict(model, X_new)
#' @export
#' @method predict krr
predict.krr = function(object, newdata, ...) {

  X_train = object$X                     # 훈련 데이터 (모델 적합 때 사용된 X)
  n_train = nrow(X_train)                # 훈련 데이터 개수
  n_new = nrow(newdata)                  # 예측할 새로운 데이터 개수

  K_new = matrix(0, n_new, n_train)      # newdata와 X_train 사이의 커널행렬 초기화

  for (i in 1:n_new) {                   # 새로운 데이터의 각 행 i에 대해
    for (j in 1:n_train) {               # 훈련 데이터의 각 행 j와 비교하여
      K_new[i, j] = exp(                 # Gaussian kernel 계산
        -object$rho *
          sum((newdata[i, ] - X_train[j, ])^2)  # ||x_new_i − x_train_j||^2
      )
    }
  }

  preds = K_new %*% object$coefficients  # 예측값 = K_new × α (α = coef_hat)
  return(as.vector(preds))               # 벡터 형태로 반환
}
