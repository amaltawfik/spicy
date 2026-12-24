# the rlm refusals keep their text

    Code
      table_regression(fit, vcov = v)
    Condition
      Error in `table_regression()`:
      ! `vcov = "HC0"` is not available for `rlm` models.
      i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
      i This class supports: classical. See ?table_regression_lm.

---

    Code
      table_regression(fit, vcov = v)
    Condition
      Error in `table_regression()`:
      ! `vcov = "CR2"` is not available for `rlm` models.
      i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
      i This class supports: classical. See ?table_regression_lm.

---

    Code
      table_regression(fit, vcov = v)
    Condition
      Error in `table_regression()`:
      ! `vcov = "bootstrap"` is not available for `rlm` models.
      i The bootstrap and the jackknife refit by least squares, not by the M-estimator.
      i This class supports: classical. See ?table_regression_lm.

