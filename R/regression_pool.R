# ---------------------------------------------------------------------------
# Models fitted on multiply imputed data in table_regression().
#
# `with()` on imputed data returns one fit per data set: class "mira"
# (mice), or "mitml.result" (mitml), a list of the fits themselves. Both
# are read without loading either package.
# ---------------------------------------------------------------------------

# The objects of an analysis of imputed data that reach table_regression():
# the fits, the result of mice::pool() and the imputed data themselves.
.MI_FIT_OBJECTS <- c("mira", "mitml.result")
.is_mi_object <- function(x) {
  inherits(x, c(.MI_FIT_OBJECTS, "mipo", "mids"))
}

# Why an object of imputed data is refused, for the message of
# validate_models_input().
.mi_reason <- function(x) {
  if (inherits(x, "mipo")) {
    return(paste0(
      "`mipo` is the result of `pool()`: it keeps neither the fits nor ",
      "their variance matrices. Pass the object that `with()` returned."
    ))
  }
  if (inherits(x, "mids")) {
    return(paste0(
      "`mids` holds the imputed data, not a model. Fit the model in each ",
      "data set first: `with(imp, lm(y ~ x))`."
    ))
  }
  sprintf(
    "`%s` holds one fit per imputed data set, which this table does not pool yet.",
    class(x)[1L]
  )
}
