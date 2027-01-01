# replicateEverything provenance: translation (Stata -> R)
# King-Zeng rare-events logit for Humphreys, JCR 2005.
# Stata relogit default: coefficient correction and robust sandwich SEs.
# Used by Tables 1-4.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

jcr_relogit <- function(formula, data) {
  mf <- stats::model.frame(formula, data = data, na.action = stats::na.omit)
  y <- stats::model.response(mf)
  X <- stats::model.matrix(formula, data = mf)
  n <- nrow(X)
  fit <- stats::glm.fit(X, y, family = stats::binomial())
  beta <- fit$coefficients
  pi <- as.numeric(fit$fitted.values)
  w <- pi * (1 - pi)
  xtwx <- crossprod(X, X * w)
  # Fall back to QR if X'WX is singular.
  xtwx_inv <- tryCatch(
    solve(xtwx),
    error = function(e) qr.solve(xtwx, tol = 1e-12)
  )
  qii <- rowSums((X %*% xtwx_inv) * X)
  xi <- 0.5 * qii * (2 * pi - 1)
  bias <- as.numeric(xtwx_inv %*% crossprod(X, w * xi))
  coef <- beta - bias
  names(coef) <- colnames(X)
  u <- y - pi
  vcov <- xtwx_inv %*% crossprod(X, X * (u^2)) %*% xtwx_inv
  dimnames(vcov) <- list(colnames(X), colnames(X))
  se <- sqrt(diag(vcov))
  names(se) <- colnames(X)
  structure(
    list(
      coefficients = coef,
      se = se,
      vcov = vcov,
      nobs = n,
      formula = formula
    ),
    class = "jcr_relogit"
  )
}
