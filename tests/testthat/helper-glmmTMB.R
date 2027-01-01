# A glmmTMB fit whose `map` holds every parameter ends the R session when glmmTMB
# was compiled with a TMB before 1.9.27, which divides by the number of
# parameters under OpenMP. The TMB installed now does not count: the code is in
# the library of glmmTMB, which keeps the version it was compiled with.
skip_if_zero_parameter_crash <- function() {
  testthat::skip_if_not_installed("glmmTMB")
  built <- get0(
    ".TMB.build.version",
    asNamespace("glmmTMB"),
    inherits = FALSE
  )
  testthat::skip_if(
    is.null(built) || built < "1.9.27",
    paste0(
      "glmmTMB was compiled with TMB ",
      if (is.null(built)) "of an unknown version" else format(built),
      ": a fit without a free parameter crashes R before TMB 1.9.27"
    )
  )
}
