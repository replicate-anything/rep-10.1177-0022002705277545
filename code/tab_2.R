# replicateEverything provenance: translation (Stata -> R)
# Table 2 — Differential effects, global sample.
# Rare-events logit of civil-war onset. Controls: warl, gdpenl, lpopl1,
# lmtnest, ncontig, instab, polity2l, ethfrac, relfrac.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helper_relogit.R")
source("code/helper_format.R")

make_tab_2 <- function(data) {
  list(
    m1 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m2 = jcr_relogit(
      onset ~ L_PC_RESERVES + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m3 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + L_PC_RESERVES + warl + gdpenl + lpopl1 + lmtnest +
        ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m4 = jcr_relogit(
      onset ~ L_PC_DIAMONDS + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m5 = jcr_relogit(
      onset ~ L_wdiagdp + warl + gdpenl + lpopl1 + lmtnest + ncontig +
        instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m6 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + L_PC_RESERVES + L_PC_DIAMONDS + L_wdiagdp +
        warl + gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l +
        ethfrac + relfrac,
      data = data
    )
  )
}

format_tab_2 <- function(object) {
  rows <- list(
    "Oil production (per capita)" = "L_PC_PRODUCTION",
    "Oil reserves (per capita)" = "L_PC_RESERVES",
    "Diamond production (per capita)" = "L_PC_DIAMONDS",
    "Agricultural value added as share of GDP" = "L_wdiagdp"
  )
  digits <- c(3, 3, 3, 3)
  show <- data.frame(Independent_Variable = names(rows), stringsAsFactors = FALSE)
  for (j in seq_along(object)) {
    fit <- object[[j]]
    show[[paste0("eq", j)]] <- vapply(seq_along(rows), function(i) {
      term <- rows[[i]]
      if (!term %in% names(fit$coefficients)) {
        return("")
      }
      jcr_cell(fit, term, digits = digits[[i]])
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
    "Table 2. Differential Effects? Global Sample (Dependent Variable: FL Measure of Civil War Onset)",
    "All variables enter with a one-period lag. Rare-events logit, post-1960 data. Controls: lag of war, lag of GDP, log of population, log of mountainousness, non-contiguity, instability, democracy, ethnic fractionalization, religious fractionalization. Absolute value of robust z-statistics in parentheses. * 10%, ** 5%, *** 1%."
  )
}
