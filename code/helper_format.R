# replicateEverything provenance: translation (Stata -> R)
# Shared table formatting for Humphreys, JCR 2005.
# Used by Tables 1-4.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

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
