# replicateEverything provenance: translation (Stata -> R)
# Table 3 — Political economy of extraction, global sample.
# Rare-events logit of onset with resource × state-strength interactions.
# Instability models use lagged instability (L_instab). Strong-state and
# Weberian models use contemporaneous instab in the Fearon-Laitin controls.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helpers.R")

make_tab_3 <- function(data) {
  # Table 3 equation IX is computationally singular in the original deposit.
  # Article Table 3 note a: "Computational problems encountered in estimating equation IX."
  list(
    m1 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + Linstab_L_PC_PRODUCTION + warl + gdpenl + lpopl1 +
        lmtnest + ncontig + L_instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m2 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + Lstrength_L_PC_PRODUCTION + L_strength + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m3 = jcr_relogit(
      onset ~ L_PC_PRODUCTION + Ler_weber_L_PC_PRODUCTION + L_er_weber + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m4 = jcr_relogit(
      onset ~ L_PC_RESERVES + Linstab_L_PC_RESERVES + warl + gdpenl + lpopl1 +
        lmtnest + ncontig + L_instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m5 = jcr_relogit(
      onset ~ L_PC_RESERVES + Lstrength_L_PC_RESERVES + L_strength + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m6 = jcr_relogit(
      onset ~ L_PC_RESERVES + Ler_weber_L_PC_RESERVES + L_er_weber + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m7 = jcr_relogit(
      onset ~ L_PC_DIAMONDS + Linstab_L_PC_DIAMONDS + warl + gdpenl + lpopl1 +
        lmtnest + ncontig + L_instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m8 = jcr_relogit(
      onset ~ L_PC_DIAMONDS + Lstrength_L_PC_DIAMONDS + L_strength + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    ),
    m9 = jcr_relogit(
      onset ~ L_PC_DIAMONDS + Ler_weber_L_PC_DIAMONDS + L_er_weber + warl +
        gdpenl + lpopl1 + lmtnest + ncontig + instab + polity2l + ethfrac + relfrac,
      data = data
    )
  )
}

format_tab_3 <- function(object) {
  resource <- c(
    "L_PC_PRODUCTION", "L_PC_PRODUCTION", "L_PC_PRODUCTION",
    "L_PC_RESERVES", "L_PC_RESERVES", "L_PC_RESERVES",
    "L_PC_DIAMONDS", "L_PC_DIAMONDS", "L_PC_DIAMONDS"
  )
  interact <- c(
    "Linstab_L_PC_PRODUCTION", "Lstrength_L_PC_PRODUCTION", "Ler_weber_L_PC_PRODUCTION",
    "Linstab_L_PC_RESERVES", "Lstrength_L_PC_RESERVES", "Ler_weber_L_PC_RESERVES",
    "Linstab_L_PC_DIAMONDS", "Lstrength_L_PC_DIAMONDS", "Ler_weber_L_PC_DIAMONDS"
  )
  strength <- c(
    "L_instab", "L_strength", "L_er_weber",
    "L_instab", "L_strength", "L_er_weber",
    "L_instab", "L_strength", "L_er_weber"
  )
  digits_res <- c(3, 3, 3, 3, 3, 3, 2, 3, 2)
  show <- data.frame(
    Variable = c("Natural resources", "Strength/weakness", "Interaction term", "Observations"),
    stringsAsFactors = FALSE
  )
  for (j in seq_along(object)) {
    fit <- object[[j]]
    show[[paste0("eq", j)]] <- c(
      jcr_cell(fit, resource[[j]], digits = digits_res[[j]]),
      jcr_cell(fit, strength[[j]], digits = 3),
      jcr_cell(fit, interact[[j]], digits = 3),
      format(fit$nobs, big.mark = ",")
    )
  }
  names(show) <- c("", "I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX")
  jcr_html_table(
    show,
    "Table 3. The Political Economy of Extraction: Global Sample (Dependent Variable: FL Measure of War Onset)",
    "Columns I–III: oil production per capita; IV–VI: oil reserves per capita; VII–IX: diamonds per capita. Within each block: instability, strong state, Weberian bureaucracy. Rare-events logit. Equation IX encountered computational problems in the original deposit (paper note a). Absolute value of z-statistics in parentheses."
  )
}
