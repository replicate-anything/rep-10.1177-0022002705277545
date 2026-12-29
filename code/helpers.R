# replicateEverything provenance: translation (Stata -> R)
# Shared estimators and display helpers for Humphreys, JCR 2005.
# Rare-events logit follows King and Zeng (1999): logit MLE, approximate
# unbiased coefficient correction, robust sandwich standard errors.
# Multinomial logit uses nnet::multinom coefficients and the analytic
# Hessian standard errors (Stata mlogit default).
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

jcr_plain_df <- function(data) {
  out <- as.data.frame(data, stringsAsFactors = FALSE)
  expected <- c(
    "iso", "year", "afr2", "warl", "onset", "polity2", "gdpenl", "lpopl1",
    "lmtnest", "ncontig", "ethfrac", "ef", "relfrac", "nwstate", "polity2l",
    "instab", "L_PRODUCTION", "L_PC_PRODUCTION", "L_RESERVES", "L_PC_RESERVES",
    "L_DIAMONDS", "L_PC_DIAMONDS", "L_wdiagdp", "L_strength", "L_instab",
    "L_er_weber", "Ler_weber_L_PC_DIAMONDS", "Ler_weber_L_PC_PRODUCTION",
    "Ler_weber_L_PC_RESERVES", "Linstab_L_PC_DIAMONDS", "Linstab_L_PC_PRODUCTION",
    "Linstab_L_PC_RESERVES", "Lstrength_L_PC_DIAMONDS", "Lstrength_L_PC_PRODUCTION",
    "Lstrength_L_PC_RESERVES", "status", "_spline1", "_spline2", "_spline3"
  )
  missing <- setdiff(expected, names(out))
  if (length(missing)) {
    stop("MH8JCR05 missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  for (nm in expected) {
    out[[nm]] <- as.numeric(out[[nm]])
  }
  out
}

# King-Zeng rare-events logit (Stata relogit default: coefficient correction, robust SEs).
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

# Multinomial logit, baseline = 0. Coefficients from nnet; SEs from the analytic Hessian.
jcr_mlogit <- function(formula, data) {
  mf <- stats::model.frame(formula, data = data, na.action = stats::na.omit)
  y <- stats::model.response(mf)
  X <- stats::model.matrix(formula, data = mf)
  n <- nrow(X)
  k <- ncol(X)
  mf$status <- factor(y, levels = c(0, 1, 2))
  fit <- nnet::multinom(formula, data = mf, trace = FALSE, maxit = 500, reltol = 1e-14)
  B <- rbind(0, stats::coef(fit))
  eta <- X %*% t(B)
  eta <- eta - apply(eta, 1, max)
  P <- exp(eta)
  P <- P / rowSums(P)
  i11 <- crossprod(X, X * (P[, 2] * (1 - P[, 2])))
  i22 <- crossprod(X, X * (P[, 3] * (1 - P[, 3])))
  i12 <- crossprod(X, X * (-P[, 2] * P[, 3]))
  info <- rbind(cbind(i11, i12), cbind(t(i12), i22))
  vcov <- solve(info)
  coefs <- stats::coef(fit)
  se <- matrix(sqrt(diag(vcov)), nrow = 2, byrow = TRUE, dimnames = dimnames(coefs))
  list(
    coefficients = coefs,
    se = se,
    vcov = vcov,
    nobs = n,
    formula = formula
  )
}

jcr_term <- function(fit, term, channel = NULL) {
  if (inherits(fit, "jcr_relogit")) {
    b <- unname(fit$coefficients[[term]])
    se <- unname(fit$se[[term]])
    return(c(coef = b, se = se, z = b / se, nobs = fit$nobs))
  }
  ch <- as.character(channel)
  b <- unname(fit$coefficients[ch, term])
  se <- unname(fit$se[ch, term])
  c(coef = b, se = se, z = b / se, nobs = fit$nobs)
}

jcr_stars <- function(z) {
  az <- abs(z)
  ifelse(!is.finite(az), "",
    ifelse(az >= 2.576, "***",
      ifelse(az >= 1.96, "**",
        ifelse(az >= 1.645, "*", ""))))
}

jcr_cell <- function(fit, term, digits = 3, channel = NULL) {
  if (is.null(fit)) {
    return("")
  }
  st <- jcr_term(fit, term, channel)
  if (!is.finite(st[["coef"]])) {
    return("")
  }
  # Equation IX in Table 3 is computationally singular; do not print exploded coefficients.
  if (abs(st[["coef"]]) > 1000) {
    return(".<br/>(.)")
  }
  ztxt <- if (is.finite(st[["z"]])) sprintf("(%.2f)%s", abs(st[["z"]]), jcr_stars(st[["z"]])) else "(.)"
  sprintf("%.*f<br/>%s", digits, st[["coef"]], ztxt)
}

jcr_html_table <- function(df, caption, note) {
  html <- knitr::kable(df, format = "html", escape = FALSE, caption = caption, row.names = FALSE)
  paste0(html, "<p><em>", note, "</em></p>")
}
