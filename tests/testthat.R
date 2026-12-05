# Entry point of `R CMD check`. `devtools::test()` does not read this file.
#
# Two tiers, chosen by NOT_CRAN, the devtools / testthat convention that
# CRAN never sets:
#
# * NOT_CRAN = "true" (devtools::check(), GitHub Actions): the full suite,
#   18,000+ expectations -- numeric oracles, engine parity, per-class
#   frames, branch coverage.
# * otherwise (CRAN): the public contract of each exported family, its
#   main test file only. The full suite needs about 20 minutes even with
#   the Stan fixtures skipped, which is not a cost to put on the check
#   farm.
#
# The CRAN tier is an ALLOW-list on purpose. The suite doubled during the
# 0.13 cycle without anyone seeing the CRAN check grow with it. With an
# allow-list, a new test file cannot lengthen that check unless a line is
# added here. A new exported function adds its main test file below.
#
# Inside a listed file, a block beyond the contract opens with
# skip_on_cran(): rendering past one smoke test per engine for the whole
# tier, resampling, replicate designs, slow fits, oracles against other
# packages, long snapshots, wording and edge cases. The largest families
# (table_categorical(), table_continuous(), table_continuous_lm(),
# table_regression() and the two survey twins) keep only their core: one
# default call, one block per argument group (by, weights, labels,
# output = "data.frame", an error), one machine-output check, one French
# call. CRAN asked for it on 2026-10-30, when this file took 450 s of its
# Windows check.

library(testthat)
library(spicy)

cran_tier <- c(
  # tabulation and association measures
  "freq",
  "cross_tab",
  "assoc",
  # variable inspection and row-wise helpers
  "varlist",
  "code_book",
  "label_from_names",
  "copy_clipboard",
  "mean_n",
  "sum_n",
  "count_n",
  # summary tables, and their survey-design twins
  "table_categorical",
  "table_continuous",
  "table_continuous_lm",
  "table_outcome",
  "table_multiresponse",
  "table_battery",
  "table_categorical_svy",
  "table_battery_svy",
  "table_continuous_svy",
  "table_outcome_svy",
  "var_labels",
  # regression tables
  "table_regression",
  "table_regression_models",
  "table_stack",
  "regression_uv",
  "regression_structured",
  "regression_broom",
  "inline",
  # styles and languages
  "spicy_style",
  "i18n"
)

if (isTRUE(as.logical(Sys.getenv("NOT_CRAN", "false")))) {
  test_check("spicy")
} else {
  test_check(
    "spicy",
    filter = paste0("^(", paste(cran_tier, collapse = "|"), ")$")
  )
}
