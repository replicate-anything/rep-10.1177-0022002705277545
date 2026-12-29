# replicateEverything provenance: translation (Stata -> R)
# Table 5 — Descriptions and summary statistics for key variables.
# Means, minima, and maxima are computed from the posted analysis file.
# Some published cells use a slightly different Fearon-Laitin extract; see README.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

make_tab_5 <- function(data) {
  vars <- list(
    list(id = "onset", Variable = "War Onset", Units = "Binary: Did a civil war begin this year?", Source = "Fearon and Laitin (2003)"),
    list(id = "warl", Variable = "War Ongoing?", Units = "Binary: Is there a war ongoing this year?", Source = "FL"),
    list(id = "lpopl1", Variable = "Log of Population", Units = "Quantity (logged)", Source = "FL"),
    list(id = "gdpenl", Variable = "GDP PPP", Units = "Thousand Dollars", Source = "FL"),
    list(id = "polity2", Variable = "Polity Index", Units = "Index", Source = "FL"),
    list(id = "lmtnest", Variable = "Mountainousness", Units = "Log of the percentage of mountainous terrain", Source = "FL"),
    list(id = "ncontig", Variable = "Noncontiguous", Units = "Binary", Source = "FL"),
    list(id = "ethfrac", Variable = "Ethnolinguistic Fragmentation", Units = "Index", Source = "FL"),
    list(id = "relfrac", Variable = "Religious Fractionalization", Units = "Index", Source = "FL"),
    list(id = "instab", Variable = "Instability", Units = "Binary: Polity shift in the past three years", Source = "FL"),
    list(id = "nwstate", Variable = "New State?", Units = "Binary: state no more than two years old", Source = "FL"),
    list(id = "anocracy", Variable = "Anocracy", Units = "Binary: Is the state neither a full democracy nor a full dictatorship?", Source = "FL"),
    list(id = "afr2", Variable = "Africa Dummy", Units = "Binary: African state", Source = "FL"),
    list(id = "L_PRODUCTION", Variable = "Oil Production", Units = "Millions of barrels per day", Source = "See text"),
    list(id = "L_PC_PRODUCTION", Variable = "Oil Production/Per Capita", Units = "Barrels per person per day", Source = "Constructed"),
    list(id = "L_RESERVES", Variable = "Oil Reserves", Units = "Billion barrels", Source = "See text"),
    list(id = "L_PC_RESERVES", Variable = "Oil Reserves/Per Capita", Units = "Thousand barrels per person", Source = "Constructed"),
    list(id = "L_DIAMONDS", Variable = "Diamonds production", Units = "Million metric carats", Source = "See text"),
    list(id = "L_PC_DIAMONDS", Variable = "Diamond Production/Per Capita", Units = "Carats per person", Source = "Constructed"),
    list(id = "L_wdiagdp", Variable = "Agricultural Production as a Share of GDP", Units = "Percentage", Source = "World Bank (2003)"),
    list(id = "L_strength", Variable = "State strength", Units = "Binary = (1 - Instability) x (1 - Anocracy)", Source = "Constructed"),
    list(id = "L_er_weber", Variable = "Weberianess", Units = "Scale: Weberian bureaucracy", Source = "Evans and Rauch (1999)"),
    list(id = "status", Variable = "Conflict Termination", Units = "0 continued, 1 victory, 2 negotiated settlement", Source = "FL and Walter")
  )
  rows <- lapply(vars, function(v) {
    x <- data[[v$id]]
    data.frame(
      id = v$id,
      Variable = v$Variable,
      Units = v$Units,
      Mean = mean(x, na.rm = TRUE),
      Min = min(x, na.rm = TRUE),
      Max = max(x, na.rm = TRUE),
      N = sum(!is.na(x)),
      Source = v$Source,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

format_tab_5 <- function(object) {
  show <- object
  show$id <- NULL
  show$N <- NULL
  show$Mean <- sprintf("%.2f", object$Mean)
  show$Min <- sprintf("%.2f", object$Min)
  show$Max <- sprintf("%.2f", object$Max)
  html <- knitr::kable(
    show,
    format = "html",
    caption = "Table 5. Descriptions and Summary Statistics for Key Variables Used in the Analysis",
    row.names = FALSE
  )
  paste0(
    html,
    "<p><em>Summaries use the posted analysis file. A few published cells (notably GDP maximum and some resource means) differ from this extract; Tables 1–4 remain the estimation sample.</em></p>"
  )
}
