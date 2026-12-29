# replicateEverything provenance: translation (Stata -> R)
# Table 4 — Conflict duration with victory and negotiation channels.
# Pooled termination: rare-events logit of status_end.
# Channels: multinomial logit of status (0 ongoing, 1 victory, 2 negotiation).
# Controls: year, lpopl1, polity2, afr2, ef, _spline1, _spline2, _spline3.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helpers.R")
library(nnet)

make_tab_4 <- function(data) {
  list(
    diamonds_pooled = jcr_relogit(
      status_end ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_DIAMONDS,
      data = data
    ),
    diamonds_mlogit = jcr_mlogit(
      status ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_DIAMONDS,
      data = data
    ),
    reserves_pooled = jcr_relogit(
      status_end ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_RESERVES,
      data = data
    ),
    reserves_mlogit = jcr_mlogit(
      status ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_RESERVES,
      data = data
    ),
    production_pooled = jcr_relogit(
      status_end ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_PRODUCTION,
      data = data
    ),
    production_mlogit = jcr_mlogit(
      status ~ year + lpopl1 + polity2 + afr2 + ef + `_spline1` + `_spline2` +
        `_spline3` + L_PRODUCTION,
      data = data
    )
  )
}

format_tab_4 <- function(object) {
  blocks <- list(
    list(res = "L_DIAMONDS", pooled = object$diamonds_pooled, multi = object$diamonds_mlogit, label = "Diamond production"),
    list(res = "L_RESERVES", pooled = object$reserves_pooled, multi = object$reserves_mlogit, label = "Oil reserves"),
    list(res = "L_PRODUCTION", pooled = object$production_pooled, multi = object$production_mlogit, label = "Oil production")
  )
  row_vars <- c("resource", "year", "polity2", "lpopl1", "ef", "afr2", "(Intercept)")
  row_labs <- c(
    "Resource",
    "Year",
    "Polity score",
    "Population (logged)",
    "Ethnic fractionalization",
    "Africa dummy",
    "Constant"
  )
  show <- data.frame(Independent_Variable = row_labs, stringsAsFactors = FALSE)
  col_i <- 1L
  for (b in blocks) {
    show[[paste0("c", col_i)]] <- vapply(row_vars, function(v) {
      term <- if (identical(v, "resource")) b$res else v
      jcr_cell(b$pooled, term, digits = 3)
    }, character(1))
    show[[paste0("c", col_i + 1L)]] <- vapply(row_vars, function(v) {
      term <- if (identical(v, "resource")) b$res else v
      jcr_cell(b$multi, term, digits = 3, channel = "1")
    }, character(1))
    show[[paste0("c", col_i + 2L)]] <- vapply(row_vars, function(v) {
      term <- if (identical(v, "resource")) b$res else v
      jcr_cell(b$multi, term, digits = 3, channel = "2")
    }, character(1))
    col_i <- col_i + 3L
  }
  names(show) <- c(
    "Independent Variable",
    "I Termination", "II Victory", "III Negotiation",
    "IV Termination", "V Victory", "VI Negotiation",
    "VII Termination", "VIII Victory", "IX Negotiation"
  )
  n_row <- c(
    "Observations",
    format(object$diamonds_pooled$nobs, big.mark = ","),
    format(object$diamonds_mlogit$nobs, big.mark = ","),
    format(object$diamonds_mlogit$nobs, big.mark = ","),
    format(object$reserves_pooled$nobs, big.mark = ","),
    format(object$reserves_mlogit$nobs, big.mark = ","),
    format(object$reserves_mlogit$nobs, big.mark = ","),
    format(object$production_pooled$nobs, big.mark = ","),
    format(object$production_mlogit$nobs, big.mark = ","),
    format(object$production_mlogit$nobs, big.mark = ",")
  )
  show <- rbind(show, n_row)
  jcr_html_table(
    show,
    "Table 4. Conflict Duration Model with Victory and Negotiation Channels",
    "Columns I–III: diamonds; IV–VI: oil reserves; VII–IX: oil production. Pooled termination uses rare-events logit; victory and negotiation channels use multinomial logit with ongoing conflict as the baseline. Splines are included but not shown. Absolute value of z-statistics in parentheses."
  )
}
