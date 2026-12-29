# replicateEverything provenance: translation (Stata -> R)
# Analysis dataset for Humphreys, Natural Resources, Conflict, and Conflict
# Resolution, JCR 2005. The posted file already stores lags and interactions.
# Stata aliases afr, lpopl, and lpop are stored as afr2, lpopl1, and lpopl1.
# status_end recodes the 0/1/2 termination measure to the pooled 0/1 outcome
# used by the Table 4 rare-events logits.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002705277545

source("code/helpers.R")

make_analysis_data <- function(data) {
  d <- jcr_plain_df(data)
  d$status_end <- ifelse(is.na(d$status), NA_real_, as.numeric(d$status > 0))
  # Fearon-Laitin anocracy: polity neither full democracy nor full dictatorship.
  d$anocracy <- ifelse(is.na(d$polity2), NA_real_, as.numeric(d$polity2 >= -5 & d$polity2 <= 5))
  d
}
