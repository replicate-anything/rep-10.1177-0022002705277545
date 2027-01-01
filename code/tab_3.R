# replicateEverything provenance: translation (Stata -> R)
# Table 3 — Political economy of extraction, global sample.
# Rare-events logit of onset with resource × state-strength interactions.
# Instability models use lagged instability (L_instab). Strong-state and
# Weberian models use contemporaneous instab in the Fearon-Laitin controls.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helper_relogit.R")
source("code/helper_format.R")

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
  resource_measure <- c(
    "Oil Production (Per Capita)",
    "Oil Reserves (Per Capita)",
    "Diamonds Production (Per Capita)"
  )
  strength_measure <- rep(c("Instability", "Strong", "Weberian"), 3)
  header_cell <- function(label, span = 1L) {
    sprintf(
      "<th colspan=\"%s\" style=\"text-align:center;\">%s</th>",
      span,
      label
    )
  }
  body_row <- function(vals) {
    paste0(
      "<tr>",
      paste0("<td style=\"text-align:left;\">", vals, "</td>", collapse = ""),
      "</tr>"
    )
  }
  html <- paste0(
    "<table>",
    "<caption>Table 3. The Political Economy of Extraction: Global Sample (Dependent Variable: FL Measure of War Onset)</caption>",
    "<thead>",
    "<tr><th></th>",
    paste0("<th style=\"text-align:center;\">", c("I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX"), "</th>", collapse = ""),
    "</tr>",
    "<tr>",
    header_cell("Measure of Natural Resources"),
    paste0(vapply(resource_measure, header_cell, character(1), span = 3L), collapse = ""),
    "</tr>",
    "<tr>",
    header_cell("Measure of Strength/Weakness"),
    paste0(vapply(strength_measure, header_cell, character(1)), collapse = ""),
    "</tr>",
    "</thead><tbody>",
    paste0(vapply(seq_len(nrow(show)), function(i) body_row(unlist(show[i, ], use.names = FALSE)), character(1)), collapse = ""),
    "</tbody></table>",
    "<p><em>All reported variables enter with a one-period lag. Rare-events logit. Controls are the Fearon-Laitin covariates. “Strong” is (1 − Instability) × (1 − Anocracy). Equation IX encountered computational problems in the original deposit (paper note a). Absolute value of z-statistics in parentheses.</em></p>"
  )
  html
}
