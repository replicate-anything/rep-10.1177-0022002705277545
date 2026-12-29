# Substantive checks for Table 3.

substantive_extract_tab_3 <- function(object) {
  substantive_extract_from_truth(object, load_step_truth())
}

substantive_check_tab_3 <- function(object) {
  stopifnot(is.list(object), length(object) == 9L)
  truth <- load_step_truth()
  compare_truth_claims(truth, substantive_extract_tab_3(object), label = "Table 3 published")
}
