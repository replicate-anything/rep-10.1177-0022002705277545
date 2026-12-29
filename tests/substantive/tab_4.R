# Substantive checks for Table 4.

substantive_extract_tab_4 <- function(object) {
  substantive_extract_from_truth(object, load_step_truth(), channel_col = TRUE)
}

substantive_check_tab_4 <- function(object) {
  stopifnot(is.list(object), length(object) == 6L)
  truth <- load_step_truth()
  compare_truth_claims(truth, substantive_extract_tab_4(object), label = "Table 4 published")
}
