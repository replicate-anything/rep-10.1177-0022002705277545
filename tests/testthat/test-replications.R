DOI <- "10.1177/0022002705277545"
FOLDER <- "10.1177_0022002705277545"
STUDY_REPO <- "replicate-anything/rep-10.1177-0022002705277545"
DISPLAY_IDS <- c("tab_1", "tab_2", "tab_3", "tab_4", "tab_5")

study_test_context <- function() {
  study_root <- normalizePath(
    testthat::test_path("..", ".."),
    winslash = "/",
    mustWork = FALSE
  )
  registry_root <- normalizePath(
    file.path(study_root, "..", "registry"),
    winslash = "/",
    mustWork = FALSE
  )
  monorepo_root <- normalizePath(
    file.path(study_root, ".."),
    winslash = "/",
    mustWork = FALSE
  )

  local_index <- data.frame(
    folder = FOLDER,
    doi = DOI,
    title = "Natural Resources, Conflict, and Conflict Resolution",
    journal = "Journal of Conflict Resolution",
    year = 2005L,
    authors = "Humphreys",
    repo = STUDY_REPO,
    stringsAsFactors = FALSE
  )

  list(
    study_root = study_root,
    registry_root = registry_root,
    monorepo_root = monorepo_root,
    local_index = local_index
  )
}

test_that("analysis_data and display steps run and match published claims", {
  testthat::skip_if_not_installed("replicateEverything")
  testthat::skip_if_not_installed("haven")
  testthat::skip_if_not_installed("nnet")
  testthat::skip_if_not_installed("knitr")

  ctx <- study_test_context()
  testthat::skip_if_not(
    file.exists(file.path(ctx$study_root, "data", "MH8JCR05.dta")),
    "study data missing"
  )

  withr::with_options(
    list(
      replicateEverything.registry_root = ctx$registry_root,
      replicateEverything.index = ctx$local_index,
      replicateEverything.use_sibling_packages = TRUE,
      replicateEverything.study_folders_root = ctx$monorepo_root
    ),
    {
      ad <- replicateEverything::run_replication(DOI, "analysis_data", given = "nothing")
      testthat::expect_true(is.data.frame(ad))

      for (what in DISPLAY_IDS) {
        obj <- replicateEverything::run_replication(DOI, what, given = "parents")
        chk <- replicateEverything:::run_substantive_check(
          obj,
          doi = DOI,
          what = what,
          study_root = ctx$study_root
        )
        testthat::expect_true(chk$checked, info = what)
        testthat::expect_true(chk$ok, info = paste(what, chk$message))

        html <- replicateEverything::run_replication(DOI, what, given = "parents", format = TRUE)
        testthat::expect_true(is.character(html))
        testthat::expect_true(grepl("<table", html[[1]], ignore.case = TRUE), info = what)
      }
    }
  )
})

test_that("baked display artifacts exist for Shiny Display", {
  ctx <- study_test_context()
  for (what in DISPLAY_IDS) {
    art <- file.path(ctx$study_root, "outputs", paste0(what, ".html"))
    testthat::expect_true(file.exists(art), info = art)
  }
  testthat::expect_true(file.exists(file.path(ctx$study_root, "outputs", "analysis_data.rds")))
})
