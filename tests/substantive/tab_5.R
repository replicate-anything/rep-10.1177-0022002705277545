# Substantive checks for Table 5.

substantive_extract_tab_5 <- function(object) {
  substantive_extract_from_truth(object, load_step_truth())
}

substantive_check_tab_5 <- function(object) {
  stopifnot(is.data.frame(object))
  truth <- load_step_truth()
  compare_truth_claims(truth, substantive_extract_tab_5(object), label = "Table 5 published")
}
