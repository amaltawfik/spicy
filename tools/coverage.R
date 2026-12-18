# Local coverage measurement.
#
#   Rscript tools/coverage.R "<testthat filter or . for all>" <out.rds>
#
# THE INVOCATION CONTRACT, learned twice (2026-08-18 and -08-27): the
# `code =` handed to covr::package_coverage() must load the
# INSTRUMENTED INSTALLED copy -- testthat::test_dir(load_package =
# "installed") -- and never reload the package from source
# (devtools::load_all / test_local). A source reload hands
# covr:::exclude() traces with NA srcrefs and it dies with
#   Error in seq.default(df[i, "first_line"], df[i, "last_line"]) :
#     'from' must be a finite number
# covr 4.0.0 no longer dies on those traces (r-lib/covr#641), so the
# exclude() wrapper this script carried is gone; a source reload still
# records nothing, and the contract below stands.

args <- commandArgs(trailingOnly = TRUE)
filter <- if (length(args) >= 1L) args[[1L]] else ""
outfile <- if (length(args) >= 2L) args[[2L]] else "cov_out.rds"
if (utils::packageVersion("covr") < "4.0.0") {
  stop("tools/coverage.R needs covr >= 4.0.0.", call. = FALSE)
}

# The instrumented package is INSTALLED into a temp lib by covr; the
# test code must load THAT copy (load_package = "installed"), never
# load_all() from source, or nothing is recorded.
code <- sprintf(
  paste0(
    'library(spicy); testthat::test_dir("tests/testthat", package = "spicy",',
    ' load_package = "installed", filter = %s, reporter = "silent",',
    " stop_on_failure = FALSE)"
  ),
  if (nzchar(filter)) sprintf('"%s"', filter) else "NULL"
)

# Without NOT_CRAN every block under skip_on_cran() is skipped, and the
# lines it runs count as uncovered. CLIPR_ALLOW keeps the clipboard
# tests from writing to the clipboard of the session.
Sys.setenv(NOT_CRAN = "true", CLIPR_ALLOW = "FALSE")
cov <- covr::package_coverage(type = "none", code = code, quiet = TRUE)
saveRDS(cov, outfile)

tal <- covr::tally_coverage(cov)
hit <- stats::aggregate(
  tal$value,
  by = list(file = tal$filename),
  FUN = function(v) sum(v > 0)
)
tot <- stats::aggregate(tal$value, by = list(file = tal$filename), FUN = length)
res <- merge(hit, tot, by = "file")
names(res) <- c("file", "hit", "total")
res <- res[res$hit > 0, ]
res <- res[order(-res$hit), ]
cat("FILES TOUCHED BY THESE TESTS:\n")
print(utils::head(res, 40), row.names = FALSE)
