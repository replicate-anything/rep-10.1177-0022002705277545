# replicateEverything provenance: translation (Stata -> R)
# Table 1 — Differential effects, Africa sample.
# Rare-events logit of civil-war onset. Controls: warl, gdpenl, lpopl1,
# lmtnest, ncontig, instab, polity2l, ethfrac, relfrac.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helper_relogit.R")
source("code/helper_format.R")

make_tab_1 <- function(data) {
  d <- data[data$afr2 == 1, ]
  list(
    m1 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = d
    ),
    m2 = jcr_relogit(
      onset ~ L_PC_RESERVES + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = d
    ),
    m3 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + L_PC_RESERVES + warl + gdpenl + lpopl1 + lmtnest +
        ncontig + instab + polity2l + ethfrac + relfrac,
      data = d
    ),
    m4 = jcr_relogit(
      onset ~ L_PC_DIAMONDS + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = d
    ),
    m5 = jcr_relogit(
      onset ~ L_wdiagdp + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = d
    ),
    m6 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + L_PC_RESERVES + L_PC_DIAMONDS + L_wdiagdp +
        warl + gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l +
        ethfrac + relfrac,
      data = d
    )
  )
}

format_tab_1 <- function(object) {
  rows <- list(
    "Oil production (per capita)" = c("L_PC_PRODUCTION", 3),
    "Oil reserves (per capita)" = c("L_PC_RESERVES", 3),
    "Diamond production (per capita)" = c("L_PC_DIAMONDS", 3),
    "Agricultural value added as share of GDP" = c("L_wdiagdp", 3)
  )
  show <- data.frame(Independent_Variable = names(rows), stringsAsFactors = FALSE)
  for (j in seq_along(object)) {
    fit <- object[[j]]
    show[[paste0("eq", j)]] <- vapply(rows, function(r) {
      term <- r[[1]]
      if (!term %in% names(fit$coefficients)) {
        return("")
      }
      jcr_cell(fit, term, digits = as.integer(r[[2]]))
    }, character(1))
  }
  names(show) <- c("Independent Variable", "I", "II", "III", "IV", "V", "VI")
  n_row <- c(
    "Observations",
    vapply(object, function(fit) format(fit$nobs, big.mark = ","), character(1))
  )
  show <- rbind(show, n_row)
  jcr_html_table(
    show,
    "Table 1. Differential Effects? Africa Sample (Dependent Variable: FL Measure of Civil War Onset)",
    "All variables enter with a one-period lag. Rare-events logit, post-1960 data. Controls: lag of war, lag of GDP, log of population, log of mountainousness, non-contiguity, instability, democracy, ethnic fractionalization, religious fractionalization. Absolute value of robust z-statistics in parentheses. * 10%, ** 5%, *** 1%."
  )
}
