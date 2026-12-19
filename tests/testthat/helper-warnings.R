# expect_no_warning() that leaves out R's own deprecation warnings (class
# deprecatedWarning). Under R-devel the engines raise them (coef() of
# pscl, geeglm()): they are not conditions of the call under test, and a
# test that counts warnings must not fail on them.
expect_no_warning_except_deprecated <- function(object) {
  seen <- character()
  value <- withCallingHandlers(
    object,
    warning = function(w) {
      if (!inherits(w, "deprecatedWarning")) {
        seen <<- c(seen, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_identical(seen, character(0))
  invisible(value)
}
