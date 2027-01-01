# Humphreys (2005) — Natural Resources, Conflict, and Conflict Resolution

Folder-backed R replication of [10.1177/0022002705277545](https://doi.org/10.1177/0022002705277545), *Journal of Conflict Resolution* 49(4): 508–537.

Study repository: [replicate-anything/rep-10.1177-0022002705277545](https://github.com/replicate-anything/rep-10.1177-0022002705277545).

This repository is an R translation of the author’s posted Stata materials (`MH8JCR05.dta`, `MH8JCR05.do`). The original Columbia URLs are no longer reliably available. The local deposit used here is `original_studies/mh_studies/03_MH8JCR05`.

## Run

From this study folder. Display uses baked files in `outputs/`:

```r
library(replicateEverything)
run_replication("local", "tab_1", format = TRUE)
```

## Layout

```
replication.yml
data/MH8JCR05.dta
code/
outputs/
truth/
tests/substantive/
tests/testthat/
```

## What is claimed

| Exhibit | Status |
|---------|--------|
| Table 1 | Onboarded in R (Africa rare-events logits) |
| Table 2 | Onboarded in R (global rare-events logits) |
| Table 3 | Onboarded in R (resource × state-strength interactions) |
| Table 4 | Onboarded in R (pooled rare-events logit and multinomial logit) |
| Table 5 | Onboarded in R as summary statistics from the posted analysis file |
| Figures | None in the published article |
| Commented `*bis` gross-quantity tables | Sensitivity checks in the do-file; not published |
| Text first differences | Reported in the prose; not a numbered exhibit |

## Translation notes

Stata `relogit` (Tomz, King, and Zeng) is implemented as King–Zeng rare-events logit: logit MLE, approximate unbiased coefficient correction, and robust sandwich standard errors. Coefficients and observation counts match the posted Stata log. Robust standard errors are close to that log; published z-statistics can differ by about 0.03 and are checked with a 0.04 tolerance.

The original do-file uses Stata aliases. The R code uses the stored names `afr2`, `lpopl1`, and `_spline1`–`_spline3`.

Table 4 pooled models call `relogit status ...` even though `status` takes values 0, 1, and 2. Stata treats nonzero outcomes as events. The R code uses `status_end = 1` when `status > 0`. Victory and negotiation channels use multinomial logit of the three-level `status`.

Table 3 equation IX (diamonds × Weberian bureaucracy) is computationally unstable in the original log; the paper reports the point estimates with missing z-statistics. The R translation hits the same singularity and displays those two cells as missing rather than exploded coefficients.

Table 5 is computed from the analysis file after `analysis_data` constructs Anocracy from Polity (`polity2` in [-5, 5]). The posted `.dta` has no Anocracy column. Summaries use pairwise nonmissing observations, as in Stata `summarize`. Explained and unexplained deviations are recorded in `notes/mismatches.md`.

## Data notes

The analysis file is a country-year panel, 1960–1999, N = 5,269. It is posted replication material, not survey microdata. This repo ships that analysis file only.

## Tests

```r
testthat::test_dir("tests/testthat")
replicateEverything::check_and_bake_study(".", build_artifacts = TRUE)
```

## Credits

Humphreys, Macartan. 2005. “Natural Resources, Conflict, and Conflict Resolution: Uncovering the Mechanisms.” *Journal of Conflict Resolution* 49(4): 508–537.
