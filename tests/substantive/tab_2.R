# Substantive checks for Table 2.

substantive_extract_tab_2 <- function(object) {
  substantive_extract_from_truth(object, load_step_truth())
}

substantive_check_tab_2 <- function(object) {
  stopifnot(is.list(object), length(object) == 6L)
  truth <- load_step_truth()
  compare_truth_claims(truth, substantive_extract_tab_2(object), label = "Table 2 published")
}
