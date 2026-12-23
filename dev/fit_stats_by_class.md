# Per-class capability & fit-stats reference

Single source of truth for everything class-specific in `table_regression()`:
what each model class supports (AME, exponentiation, extra rendered blocks) and
its `show_fit_stats` default. The checklist for the per-class passes.

Legend: ✅ shipped/decided · 🔶 proposed / planned (validate in the per-class
pass) · ⚙ needs a new computation or token · ❌ deliberately refused · — n/a.

---

## 1. Capability matrix

Columns:
- **Class** — the S3 class dispatched on (`as_regression_frame.<class>`).
- **Package · function** — what the user actually calls.
- **AME** — average marginal effect: `✅` single (response scale), `✅ per-cat`
  (one column per outcome category), `✅ per-outcome` (per non-reference level),
  `❌` refused, `🔶` a *different* estimand is planned. Source: frame
  `info$supports$ame`.
- **Exp.** — what `exponentiate = TRUE` yields (`OR`/`IRR`/`HR`/`RR`/`TR`/`RRR`),
  or `—` (identity / not applicable). Source: `info$supports$exponentiate`.
- **Extra block** — a subordinate rendered block beyond the coefficient rows
  (drives `parent_var` / section rendering), or `—`.

| Class | Package · function | AME | Exp. | Extra block |
|---|---|---|---|---|
| `lm` | `stats::lm` | ✅ | — | — |
| `glm` | `stats::glm` | ✅ | OR / IRR / RR | — |
| `svyglm` | `survey::svyglm` | ✅ (design-based) | OR / IRR | — |
| `svyolr` | `survey::svyolr` | ✅ per category (design-based) | OR (logit) | Thresholds |
| `svycoxph` | `survey::svycoxph` | ❌ hazard scale; ❌ RMST / risk-diff (row bootstrap ignores the design) | HR | — |
| `gam` | `mgcv::gam` | ✅ | OR / IRR (link) | 🔶 smooth-terms (edf) |
| `lm_robust` / `iv_robust` | `estimatr::*` | ✅ | — | — |
| `rq` | `quantreg::rq` | ✅ | — | — |
| `feols` / `feglm` | `fixest::*` | ✅ | feglm: OR/IRR | 🔶 fixed-effects summary |
| `lmerMod` / `glmerMod` | `lme4::lmer` / `glmer` | ✅ | glmer: OR/IRR | **Random effects rows** ✅ (+ opt-in `re_test` lrt/rlrt) |
| `glmmTMB` | `glmmTMB::glmmTMB` | ✅ (CR0 / CR1: the sandwich through marginaleffects' Jacobian) | link-dep (IRR for nbinom*/truncated_*) | **Random effects rows** ✅ + **Zero-inflation** ✅ + **Dispersion** ✅ |
| `lme` | `nlme::lme` | ✅ | — | **Random effects rows** ✅ (+ `re_test` for simple single-group random formulas) |
| `polr` | `MASS::polr` | ✅ **per-cat** | OR (logit) / exp(B) | **Thresholds** ✅ |
| `clm` | `ordinal::clm` | ✅ **per-cat** | OR (logit) / exp(B) | **Thresholds** ✅ |
| `multinom` | `nnet::multinom` | ✅ **per-outcome** | RRR | per-outcome coef blocks |
| `mlogit` | `mlogit::mlogit` | ❌ no `slopes()` | OR | per-alternative rows |
| `betareg` | `betareg::betareg` | ✅ | OR (mean link) | 🔶 precision φ (now footer) |
| `hurdle` / `zeroinfl` | `pscl::*` | ✅ (combined-response) | IRR (count) + OR (logit zero block; link-gated) | **Zero hurdle** / **Zero-inflation** rows ✅ |
| `survreg` | `survival::survreg` | ✅ | TR (AFT) | 🔶 scale (now footer) |
| `coxph` | `survival::coxph` | ❌ hazard scale; 🔶 RMST / risk-diff | HR | — |
| `ols` | `rms::ols` | ✅ | — | — |
| `lrm` | `rms::lrm` | ✅ | OR | — |
| `orm` | `rms::orm` | 🔶 per-cat | OR | 🔶 Thresholds |
| `cph` | `rms::cph` | ❌ (Cox) | HR | — |
| `Glm` | `rms::Glm` | ✅ | link-dep | — |
| `flexsurvreg` | `flexsurv::flexsurvreg` | ✅ | TR / HR (dist) | per-distribution-param |
| `brmsfit` / `stanreg` | `brms::brm` / `rstanarm::*` | ✅ | link-dep | **random effects** (if multilevel) |
| `nls` | `stats::nls` | ❌ nonlinear | — | — |

Notes:
- **AME estimand differs by family**: identity models (`lm`, `lme`, `ols`) return
  the slope itself; `glm`/`betareg`/`gam`/`svyglm` return a response-scale
  (probability / rate) effect; ordinal & multinomial return a *matrix* of
  per-category / per-outcome probability effects (`outcome_level`); Cox refuses
  (the hazard scale has no single marginal-probability effect) — the planned
  replacement is an RMST-difference / risk-difference via g-computation
  (roadmap). `mlogit` is refused because `marginaleffects` has no `slopes()`
  method for its one-row-per-alternative data.
- **Extra block** is the axis that reuses the `parent_var` / section machinery:
  `Thresholds` (ordinal, shipped) and the future `random effects` block share
  the exact same rendering path — a subordinate labelled block of rows — which
  is why the section-separator primitive should be built once and generally.

### 1b. Argument & robust-SE support (varies by class)

What each class accepts for the cross-cutting arguments. `vcov` / `cluster` is
the highest-variance axis — a wrong request errors with a class-specific
supported list. Ordinal is verified below; other rows are filled + confirmed in
the per-class passes.

| Class | `vcov` backends | `ci_method` | `standardized` |
|---|---|---|---|
| `lm` | classical, HC*, CR* | wald (profile → error) | refit + posthoc/basic/smart |
| `glm` | classical, HC*, CR* | wald, **profile** (`confint.glm`) | refit + posthoc/... |
| `polr` / `clm` | classical, CR0–CR3 (**no HC***) | wald, **profile** (predictors via `confint`; thresholds stay Wald) | refit (posthoc/basic run but dubious on a categorical outcome) |
| mixed (`lmer`/`lme`) | ✅ classical, CR* (clubSandwich, Satterthwaite df) | wald (+ Satterthwaite df) | refit |
| `glmer` | ✅ classical only (no clubSandwich method) | wald | refit |
| `glmmTMB` | ✅ classical, CR0 and CR1 (glmmTMB's own sandwich, >= 1.1.15; CR1 = CR0 x G/(G-1); covers the zi / disp blocks too; default cluster = top-level grouping factor; REML, ordinal family and crossed REs without a containing cluster refused) | wald | refit |
| `coxph` / `cph` | ✅ classical, CR* (Lin–Wei dfbeta) | wald | refit |
| `zeroinfl` / `hurdle` | ✅ classical, CR1 (`sandwich::vcovCL`; covers BOTH components; **no HC***); negative-binomial fits classical only (estfun() has no score for theta) | wald | refit |
| others | 🔶 per-class | 🔶 | 🔶 |

Notes:
- `cluster` requires a `CR*` (cluster-robust) `vcov`; it then also flows into
  the AME uncertainty (robust-vcov-aware AME).
- `exponentiate` yields an **odds ratio only under a logit link**; other links
  (probit, cloglog, cauchit) produce a generic `exp(B)` header, never "OR".
- `ci_method = "profile"` is accepted **only** for `glm` / `polr` / `clm` (the
  classes with a genuine `confint()` profile path, pinned by `class(f)[1]`);
  any other class now **errors** with a clear message rather than silently
  returning Wald. For ordinal it profiles the predictor coefficients
  (`confint.polr` / `confint.clm`); the cut-point thresholds stay Wald. A robust
  `vcov` takes precedence (profile is model-based, so its Wald-robust CIs win).
- **Footer disclosure**: profile is a CI-only refinement (estimate, SE,
  statistic and p stay Wald; the CI is not `est ± z·SE`), so when profile CIs
  are actually shown the footer states `<N>% CIs: profile likelihood.` (APA /
  SAMPL / STROBE: disclose how uncertainty was computed).

---

## 2. Fit-stats — decided / shipped

**Default** = what a bare `table_regression(fit)` shows; **Optional** = other
field-standard tokens available via `show_fit_stats`. Tokens absent from a
frame's `fit_stats` are skipped per row, so listing an unavailable token is
harmless.

| Class(es) | Default | Notes |
|---|---|---|
| `lm` | `nobs, r2, adj_r2` | ✅ |
| `glm` logit on a binary response (0/1, factor, logical), `rms::Glm` twin | `nobs, pseudo_r2_tjur, pseudo_r2_mcfadden, aic` | ✅ 2026-11-14 (ADR `dev/decisions/2026-11-14-pseudo-r2-defaults.md`); Nagelkerke opt-in |
| `glm` other binomial (probit, cloglog, grouped), Poisson, `glm.nb`, `negative.binomial(theta)` | `nobs, pseudo_r2_mcfadden, aic` | ✅ 2026-11-14; Nagelkerke, Tjur (binomial) and `r2_deviance` (not binomial) opt-in |
| `glm` continuous (gaussian, Gamma, inverse Gaussian, Tweedie) | `nobs, r2_deviance, aic` | ✅ 2026-11-14; McFadden / Nagelkerke refused (unit-dependent) |
| `glm` quasi families | `nobs` | ✅ no likelihood; `r2_deviance` opt-in |
| `gam` / `bam` | `nobs`, the R-squared rows of the `glm` of its family, `aic` | ✅ since 0.15: Tjur and McFadden for a logit on a binary outcome, McFadden for the other binomial, Poisson and `nb()` fits, `r2_deviance` (mgcv's `dev.expl`) for a continuous family; `adj_r2` is mgcv's `r.sq`, `r2` is blank |
| survey: `svyglm` | `nobs, weighted_nobs, aic` | ✅ EXCLUDED from `any_glm` (2026-08, survey P2): no likelihood, so no pseudo-R²; the `aic` is the design-based AIC of Lumley & Scott (2015), read by name from survey's three-element `extractAIC`. `eff_p` opt-in. |
| survey: `svyolr` | `nobs, weighted_nobs` | ✅ no likelihood at all: AIC / BIC / logLik / deviance are NA in the frame, so an explicit token cannot republish them |
| survey: `svycoxph` | `nobs, weighted_nobs, n_events` | ✅ EXCLUDED from `any_coxph`; concordance in the footer; `deviance()` is a sign-flipped LRT on one engine and 0 on the other |
| mixed: `lmer`/`glmer`, `glmmTMB`, `lme` | `nobs, r2_marginal, r2_conditional, AIC, BIC` | ✅ Nakagawa R² |
| mixed, ICC row | `icc` in the default, after `n_groups` | one random intercept; `lmer`, `lme` and Gaussian `glmmTMB`, and since 0.15 the same families for `glmmTMB` as for `glmer`: binomial (logit, probit, cloglog) and Poisson log, on the link scale (`.nakagawa_var_d()`). None for the other families, a zero-inflated fit, a random slope (a lone `(0 + x | g)` included), a dispersion formula, the ordinal family; several grouping factors: none, and the note says why |
| ordinal: `polr`, `clm` | `nobs, pseudo_r2_mcfadden, aic` | ✅ McFadden = Stata `ologit`; Nagelkerke (SPSS PLUM) opt-in since 2026-11-14; closed-form null LL |
| `multinom`, `rms::lrm` (binary and ordinal) | `nobs, pseudo_r2_mcfadden, aic` | ✅ 2026-11-14; n of Nagelkerke = sum of the weights |
| **universal fallback** (any class not matched above) | `nobs, AIC` | ✅ safety net; no blank block |

## 3. Fit-stats — proposed per-class (🔶 to validate + build)

| Class | Proposed default | Optional | New work ⚙ |
|---|---|---|---|
| `multinom` | `nobs, pseudo_r2_mcfadden, AIC` (Nagelkerke left the default 2026-11-14) | BIC, logLik, LR χ² | SHIPPED 2026-07-10: closed-form null LL shared with the ordinal path; multinom keeps weights on `fit$weights`, not in the model frame |
| `coxph` | `nobs, concordance, r2_nagelkerke, AIC` | LR/Wald/score χ², BIC | concordance; Cox R² |
| `survreg` | `nobs, logLik, AIC, scale` | BIC, LR χ² | scale, logLik tokens |
| `betareg` | `nobs, pseudo_r2, AIC` | φ, BIC, logLik | betareg pseudo-R² + φ |
| `gam` | `nobs, dev_explained, adj_r2, AIC` (NOT shipped: the default is in section 2) | REML/GCV, edf, scale | dev_explained token (the value is in the frame), edf |
| `svyglm` | SHIPPED 2026-08 (survey P2) as `nobs, weighted_nobs, aic`; see section 2. `deviance` deliberately NOT offered: it is on the scale of the sum of the weights. | `eff_p` | design-based set |
| `mlogit` | `nobs, pseudo_r2_mcfadden, logLik, AIC` (NOT shipped: the frame carries no pseudo-R², and the default is the universal `nobs, aic`; checked 2026-11-14) | Nagelkerke, LR χ² | McFadden mlogit |
| `fixest` | feols: `nobs, r2, within_r2, AIC`; feglm: `nobs, pseudo_r2, AIC` | RMSE, BIC, #FE | within-R², #FE |
| `rms` | ols→lm; lrm→`nobs, C, r2_nagelkerke, Brier`; cph→coxph; orm→ordinal | LR χ², Dxy, g | C-index, Nagelkerke, Brier |
| Bayesian (`brms`/`rstanarm`) | `nobs, r2_bayes, looic` | WAIC, ELPD | Bayesian R², LOO-IC/WAIC |
| `estimatr` | `nobs, r2, adj_r2` (as lm) | RMSE, F | — |
| `flexsurv` | `nobs, logLik, AIC` | BIC | — |
| `pscl` (`hurdle`/`zeroinfl`) | `nobs, logLik, AIC` | BIC, Vuong | — |

## 4. Token status (spicy vocabulary)

Existing renderable tokens (`R/regression_validate.R` `$show_fit_stats`):
`nobs, weighted_nobs, r2, adj_r2, omega2, pseudo_r2_mcfadden,
pseudo_r2_nagelkerke, pseudo_r2_tjur, r2_deviance, r2_marginal,
r2_conditional, sigma, rmse, f2, aic, aicc, bic, deviance, log_lik,
concordance` + the `*_change` nested-comparison family (lowercase since
0.13; `log_lik` and `concordance` since 2026-11-18).

Tokens the per-class work will likely need to ADD (⚙): `edf`, `brier`,
`lr_chisq` (+ df / p). `dev_explained` is not one: mgcv's deviance
explained is the `r2_deviance` row (2026-11-18).

## 5. Design invariants (do NOT break)

- ONE data-driven renderer; the fit-stats value + every block is placed by the
  shared renderer keyed on frame features (`estimate_type`, `outcome_level`,
  `parent_var`, `is_threshold`), never a `switch(class(fit))` render fork.
- Class is inspected in ONE contained place — the `table_regression()`
  argument-resolution step (the `show_fit_stats` / capability defaults) — not
  scattered through the renderer.
- Every extra block (Thresholds, random effects, per-outcome) reuses the SAME
  subordinate-block rendering path; build the section-separator primitive once,
  generally, not per-class.
- Cross-validate every new stat / AME estimand to an external oracle
  (`performance`, `marginaleffects`, the model's own `summary()`, Stata / SPSS)
  to machine precision (pro-grade validation rule).


## Addendum 2026-07-10: negbin dispersion tokens

`MASS::glm.nb`: opt-in `show_fit_stats` tokens `theta` (NB2 dispersion,
V = mu + mu^2/theta) and `alpha` (= 1/theta, Stata nbreg convention).
SHIPPED with the counts-vignette backlog clearance; values sourced from
fit$theta (oracle-exact). Update 2026-11-04: the rows now also cover
`lme4::glmer.nb()` (and every negative-binomial `glmer`), fixest
`fenegbin()`, mgcv `nb()`, negative-binomial pscl `zeroinfl()` /
`hurdle()` (count theta) and glmmTMB `nbinom2`; `delta` covers glmmTMB
`nbinom1`. They are ANY-gates: refused only when no model in the table
has the parameter; a theta fixed in a `glm()` or mgcv call has no row.

## Addendum 2026-07-21: shipped since the last refresh (supersedes rows above)

**Section 1b (vcov / ci_method / standardized) updates:**

| Class | `vcov` backends | `standardized` |
|---|---|---|
| `rq` | ✅ own family: classical→**nid** (default), `iid`, `ker`, `rank` (CI-only), native `bootstrap` (cluster = Hagemann wild gradient ONLY route); HC*/CR*/jackknife refused | refused |
| `multinom` | ✅ classical, CR* (sandwich >= 3.1-2); HC* refused | refused |
| `polr`/`clm` | (as above) + thresholds reweighted from the clustered vcov; partial-PO/scale `clm` = classical only | refit only |
| Bayesian | vcov refused (no sandwich analogue) | ✅ posthoc/basic/smart on fixed-effects stan_glm-style ONLY (draws-native affine rescale; multilevel / stan_polr / stan_betareg / brmsfit refused) |

**Section 2 (defaults now decided/shipped):**

| Class(es) | Default | Notes |
|---|---|---|
| `fixest` feols | `fixed_effects, nobs, r2, within_r2, aic` | ✅ FE block = Yes/No rows keyed on INTERCEPT absorption (fixef_terms, NOT fixef_sizes — slope-only trap); rich engines display Yes/No, as_structured keeps 1/0/NA |
| `fixest` feglm/fepois | `fixed_effects, nobs, pseudo_r2_mcfadden, aic` | ✅ fixest's own `pr2` |
| `multinom` | `nobs, pseudo_r2_mcfadden, aic` | ✅ shipped 2026-07-10; Nagelkerke left the default 2026-11-14 |
| `coxph` | `nobs, n_events, aic` | ✅ (concordance = footer note, or opt-in `concordance` row since 2026-11-18; r2/LR tokens still 🔶) |
| Bayesian | `nobs, r2_bayes` | ✅ elpd_loo/looic/waic opt-in |
| `betareg` | (universal fallback) + opt-in `phi` | ✅ phi back-transformed from link.phi (y ~ x \| 1 trap); refused with precision covariates |

**Section 4 (token vocabulary shipped):** `phi`, `fixed_effects`,
`within_r2`, `theta`/`alpha`, `n_events`, `r2_bayes`, `elpd_loo`,
`looic`, `waic`, `mcse`/`pd`/`rhat`/`ess_*` (Bayesian columns, not
fit-stats). `n_groups` now renders ONE `N (<factor>)` row per grouping
factor in BOTH renderers (crammed cell retired; legacy compaction
column = NA placeholder).

**Section 1 capability updates:** coxph AME→`rmst`/`risk_diff`
estimands SHIPPED (coxph + survreg only; cph/flexsurvreg get neither);
Bayesian AME draws-native SHIPPED; ordinal Thresholds block SHIPPED
(+ clm Non-proportional effects); polr/clm profile CIs shipped.

## Addendum 2026-11-14: R-squared defaults by family

Decided in `dev/decisions/2026-11-14-pseudo-r2-defaults.md` (section 2
above carries the new rows). A logit on a binary response shows Tjur's
then McFadden's R-squared; the other discrete families McFadden's alone;
the continuous `glm` families the new `r2_deviance` (1 - D / D0), with
McFadden and Nagelkerke refused there because they depend on the unit of
y. Nagelkerke left every default. A binomial fit is measured on its
Bernoulli trials (n = sum of the prior weights), so a grouped fit gives
the values of its expanded 0/1 rows; weights enter n as their sum for
every family (`multinom` and binary `lrm` included).

Two rows of this file had drifted from the behavior and were corrected:
`gam` never showed a pseudo-R-squared (its frame stores `dev_explained`
without a token), and `mlogit` was planned with McFadden but shows the
universal `nobs, aic`. Neither behavior changed in this lot.

## Addendum 2026-11-18: log_lik, concordance, GAM deviance R-squared

Decided in `dev/decisions/2026-11-18-fit-stats-tokens.md`. Three opt-in
tokens, no default changed. `log_lik` is `stats::logLik()` of the fit,
the likelihood the AIC row comes from, refused when no model of the
table has one (and for Bayesian and GEE fits). `concordance` is the C of
a `coxph` or `svycoxph` fit; the footer sentence leaves the note when the
row is shown; `rms::cph` has none. `r2_deviance` covers `gam` / `bam`
fits of the count, continuous and quasi families: it is mgcv's
`dev.expl`, equal to the deviance R-squared of the glm twin. A GAM's `r2`
cell is blank (mgcv's `r.sq` is adjusted, the `adj_r2` row). McFadden,
Nagelkerke and Tjur are refused for a table of GAMs, deviance and BIC for
a table of design fits: they used to render nothing.

## Addendum 2026-11-19: no silent token

Decided in `dev/decisions/2026-11-19-fit-stats-requested-rows.md`. A
token named in `show_fit_stats` must give a row for at least one model of
the table, or the call is refused (`spicy_invalid_input`). One check runs
after the frames are built and the change statistics attached
(`.reg_check_requested_rows()`, R/table_regression.R; the stack checks
its panels together); the class gates above keep their own messages and
run first. The token columns of the matrices in this file therefore read
"refused" wherever they used to read "skipped" for a table of one class.
Tokens of the class-aware default are not checked: a default token
without a value is still left out, and a dash still fills the cell of a
model beside one that has the value. Change tokens need `nested = TRUE`.
`tests/testthat/test-fit_stats_requested_rows.R` sweeps every token over
one fit per class.

## Addendum 2026-12-17: mmrm, plm, lmrob, glmrob

Four classes added on 2026-12-17 (decision records
`dev/decisions/2026-12-17-mmrm.md`, `-plm.md`, `-robustbase.md`). The
cells are read from the registry (`R/table_regression_models.R`) and the
frame code, and each was checked by execution on 2026-12-17 (`exponentiate = TRUE`
warns and is ignored on the identity-link classes).

**Section 1 (capabilities):**

| Class | Package · function | AME | Exp. | Extra block |
|---|---|---|---|---|
| `mmrm` | `mmrm::mmrm` | ✅ | — | — (the covariance structure is in the note) |
| `plm` | `plm::plm` | ✅ (❌ for an IV fit) | — | **Random effects** rows (random-effects model) |
| `lmrob` | `robustbase::lmrob` | ✅ | — | — |
| `glmrob` | `robustbase::glmrob` | ✅ (❌ for the BY and WBY methods) | OR / IRR / MR (link) | — |

**Section 1b (arguments):**

| Class | `vcov` backends | `ci_method` | `standardized` |
|---|---|---|---|
| `mmrm` | classical only: the variance the fit was estimated with (its `vcov` argument: asymptotic, Kenward-Roger or empirical); no `cluster` | wald | refused |
| `plm` | classical, CR0-CR3, CR1S (classical only for a between model or random two-way effects; no CR2 / CR3 for an IV fit); HC*, bootstrap, jackknife refused | wald | refused |
| `lmrob` | classical only | wald | refused |
| `glmrob` | classical only | wald | refused |

`df`: `mmrm` takes `Inf`, a number, `"residual"` and `"clusters"` (an
empirical variance); `plm` `Inf`, a number, `"residual"` and
`"clusters"` (a CR* variance, clusters = the individuals without
`cluster`); `lmrob` `Inf`, a number and `"residual"`; `glmrob` `Inf`
and a number.

**Section 2 (fit statistics):**

| Class(es) | Default | Notes |
|---|---|---|
| `mmrm` | `nobs, n_groups, aic, bic` | AIC and BIC as `mmrm` computes them; `aicc`, `deviance`, `log_lik` opt-in |
| `plm` pooling, fd, between | `nobs, n_groups, r2, adj_r2` | not IV; `within_r2`, `between_r2` and `overall_r2` opt-in for a between model, `sigma` opt-in |
| `plm` within | `fixed_effects, nobs, n_groups, within_r2` | `within_r2` and `r2` not IV; `r2`, `between_r2`, `overall_r2`, `sigma` opt-in |
| `plm` random | `nobs, n_groups, overall_r2, icc` | `overall_r2` not IV, `icc` one-way and not IV; `within_r2`, `between_r2`, `sigma` opt-in |
| `rlm` | `nobs` | `sigma` opt-in; no AIC, BIC or log-likelihood since 2026-12-18 (an M-estimator maximizes no likelihood) |
| `lmrob` | `nobs, r2_robust, adj_r2_robust` | robust R² of `summary.lmrob()`; `sigma`, `n_outliers` opt-in |
| `glmrob` | `nobs` | no other token |

## Stale rows noticed on 2026-12-17 (not rewritten)

Listed here for a later refresh; the registry is the source of truth.
Section 1 lacks most classes added since July (`rlm`, `gls`, `geeglm`,
`clmm`, `tobit`, `ivreg`, `logistf`, `brglmFit`, `negbin`, `selection`,
`flexsurvreg` AME, the survey engines' blocks); `orm` has no registry
row; the smooth-terms, precision, RMST and fixed-effects cells marked
🔶 have shipped; `glm` and `multinom` exponentiation labels differ
from the registry. Section 1b gives `coxph` / `cph` all CR* and
`polr` / `clm` CR0-CR3 where the registry lists CR0 and CR1 only.
Section 2 gives the mixed models `nobs, r2_marginal, r2_conditional,
AIC, BIC` where the registry adds `n_groups` and `icc`. Section 4
predates most of the vocabulary.
