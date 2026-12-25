# GEE models in table_regression()

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
reads the generalized estimating equations of
[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html). The
coefficients are population-averaged (marginal) effects, on the scale of
the link or as ratios under `exponentiate = TRUE`. The sandwich standard
errors the fit computed are the displayed inference.

## Usage

    table_regression(
      models,
      vcov = "classical",
      cluster = NULL,
      ci_method = c("wald", "profile", "boot_percentile", "hdi"),
      df = NULL,
      standardized = c("none", "refit", "posthoc", "basic", "smart", "pseudo"),
      exponentiate = FALSE,
      show_columns = NULL,
      show_fit_stats = NULL,
      nested = FALSE,
      ...  # the arguments of every class: see ?table_regression
    )

This family has no argument of its own. The other arguments are
documented in
[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md);
the values they take for GEE fits are listed below.

## Arguments

- `vcov`, `cluster`:

  `"classical"` only (the fit's own). See [Standard errors, degrees of
  freedom and
  intervals](#sec-standard-errors-degrees-of-freedom-and-intervals).

- `ci_method`:

  `"wald"` only.

- `df`:

  `Inf`, a number, `"clusters"` (fit by clusters). `"clusters"` is
  `G - 1` on the clusters of the fit.

- `standardized`:

  Refused.

- `exponentiate`:

  `TRUE` gives OR / IRR / RR / MR / HR (link). The ratio follows the
  link, as for a [`glm()`](https://rdrr.io/r/stats/glm.html): OR for a
  logit, and for a log link IRR, RR or MR by family. An identity link is
  left as it is, with a warning.

- `show_columns`:

  `"b"`, `"se"`, `"ci"`, `"t"`, `"p"` and `"p_adj"`, and beyond them:

  - *Marginal effects*: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`.

  - *Collinearity*: `"vif"`.

  - *Sample*: `"n_events"` (binomial).

  A `df` given as a number fills `"df"` where the tests are z tests. The
  VIF is that of the variance under the working correlation.

- `show_fit_stats`:

  The rows shown by default: `"nobs"`, `"n_groups"`,
  `"max_cluster_size"`. The other tokens are on
  [table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).
  See [Fit statistics](#sec-fit-statistics).

- `nested`:

  Refused. See [What is refused, and why](#sec-what-is-refused-and-why).

## Engines

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| Class | Engine | AME | Exponentiate | Blocks | vcov |
| `geeglm` | [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) | yes | OR / IRR / RR / MR / HR (link) | \- | classical (the fit's own) |

AME: whether the average-marginal-effects columns are available.
Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
labeled blocks of rows the class adds below its coefficients. vcov: the
values of `vcov` the class accepts. The same row is returned by
`subset(table_regression_models(), family == "Population-averaged (GEE)")`.

## What the table shows

One row per coefficient. The title names the model by its family and
says that it is population-averaged. The note gives the working
correlation structure with its estimated alpha, the kind of standard
errors and the variable that holds the clusters.

## Standard errors, degrees of freedom and intervals

GEE is robust by construction: the fit's own sandwich (or jackknife)
standard errors, chosen by geeglm's `std.err =` option and clustered on
its `id =`, are the displayed inference. The tests are Wald z.

## Fit statistics

By default the table reports the cluster structure,
`c("nobs", "n_groups", "max_cluster_size")`: n, `Groups (<id>)` and the
size of the largest cluster. On request, `"qic"` and `"qicu"` give the
quasi-likelihood information criteria (Pan 2001) and `"scale"` the
dispersion parameter. See
[table_regression_tokens](https://amaltawfik.github.io/spicy/reference/table_regression_tokens.md).

## What is refused, and why

- `HC*`, `CR*`, the resamplers and `cluster`, with a pointer to the
  options of the fit: refit with `std.err =` or `id =`.

- The AIC, the BIC, the log-likelihood, the pseudo-R-squared, the term
  tests and `nested = TRUE`: GEE is estimated by quasi-likelihood and
  has no likelihood. Compare working models by their QIC.

- `standardized`: there is no established convention for a
  population-averaged coefficient.

- `df = "residual"`.

## References

Pan, W. (2001). Akaike's information criterion in generalized estimating
equations. *Biometrics*, 57(1), 120-125.
[doi:10.1111/j.0006-341X.2001.00120.x](https://doi.org/10.1111/j.0006-341X.2001.00120.x)

## See also

[`table_regression()`](https://amaltawfik.github.io/spicy/reference/table_regression.md)
for the arguments shared by all classes;
[`table_regression_models()`](https://amaltawfik.github.io/spicy/reference/table_regression_models.md)
for the registry of supported classes and the other families;
[table_regression_mixed](https://amaltawfik.github.io/spicy/reference/table_regression_mixed.md)
for subject-specific models; the [GEE regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-gee.html)
article, and the section [Population-averaged alternatives:
GEE](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html#population-averaged-alternatives-gee)
of the [Mixed-effects regression
tables](https://amaltawfik.github.io/spicy/articles/table-regression-mixed.html)
article for the contrast with subject-specific mixed models.
