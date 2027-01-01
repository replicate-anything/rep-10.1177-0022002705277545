# replicateEverything provenance: translation (Stata -> R)
# Analysis dataset for Humphreys, Natural Resources, Conflict, and Conflict
# Resolution, JCR 2005. The posted file already stores lags and interactions.
# Stata aliases afr, lpopl, and lpop are stored as afr2, lpopl1, and lpopl1.
# status_end recodes the 0/1/2 termination measure to the pooled 0/1 outcome
# used by the Table 4 rare-events logits.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

make_analysis_data <- function(data) {
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  numeric_cols <- c(
    "iso", "year", "afr2", "warl", "onset", "polity2", "gdpenl", "lpopl1",
    "lmtnest", "ncontig", "ethfrac", "ef", "relfrac", "nwstate", "polity2l",
    "instab", "L_PRODUCTION", "L_PC_PRODUCTION", "L_RESERVES", "L_PC_RESERVES",
    "L_DIAMONDS", "L_PC_DIAMONDS", "L_wdiagdp", "L_strength", "L_instab",
    "L_er_weber", "Ler_weber_L_PC_DIAMONDS", "Ler_weber_L_PC_PRODUCTION",
    "Ler_weber_L_PC_RESERVES", "Linstab_L_PC_DIAMONDS", "Linstab_L_PC_PRODUCTION",
    "Linstab_L_PC_RESERVES", "Lstrength_L_PC_DIAMONDS", "Lstrength_L_PC_PRODUCTION",
    "Lstrength_L_PC_RESERVES", "status", "_spline1", "_spline2", "_spline3"
  )
  for (nm in numeric_cols) {
    d[[nm]] <- as.numeric(d[[nm]])
  }
  d$status_end <- ifelse(is.na(d$status), NA_real_, as.numeric(d$status > 0))
  # Fearon-Laitin anocracy: polity neither full democracy nor full dictatorship.
  d$anocracy <- ifelse(is.na(d$polity2), NA_real_, as.numeric(d$polity2 >= -5 & d$polity2 <= 5))
  d
}
