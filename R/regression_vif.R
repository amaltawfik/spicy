# The variance inflation factor of each term (`show_columns = "vif"`).
#
# One value per model term: the generalized variance inflation factor of
# Fox and Monette (1992), GVIF = det(R[t, t]) det(R[-t, -t]) / det(R), with
# R the correlation matrix of the coefficients of the mean model without
# the intercept and t the coefficients of the term, raised to 1 / df (df =
# the number of these coefficients). It is the ordinary VIF of a term of
# one coefficient, comparable across terms, and does not depend on the
# coding of a factor (Fox and Weisberg 2019, section 8.8).
#
# R comes from the model's own covariance, whatever `vcov` the table asks
# for: collinearity is a property of the design, not of the sandwich.
#
# A term that takes part in an interaction has none: its value would depend
# on where the other variable is centered. The value is stored as the
# term-level tests are, on each coefficient row of the term
# (`estimate_type = "vif"`), with the number of coefficients in `df`.

# The classes whose VIF is checked against car::vif() or
# performance::check_collinearity() (tests/testthat/test-vif.R), by the
# first class of the fit, so that a subclass is not taken for its parent.
# The two differ on a survreg fit whose scale is estimated: vcov() then has
# a `Log(scale)` row (one per stratum), which car::vif() leaves in the
# correlation matrix. It is no coefficient of the mean model and stays out
# here, as car::vif() leaves out the thresholds of a polr.
.VIF_CLASSES <- c(
  "lm",
  "glm",
  "negbin",
  "lmerMod",
  "lmerModLmerTest",
  "glmerMod",
  "glmmTMB",
  "lme",
  "polr",
  "clm",
  "coxph",
  "survreg"
)

# Refuses the token `"vif"` where no model of the table has one, and says
# which models leave its cells empty otherwise.
.check_vif_token <- function(
  models,
  show_columns,
  pooled = FALSE,
  panel = NULL,
  call = rlang::caller_env()
) {
  if (!"vif" %in% show_columns) {
    return(invisible(NULL))
  }
  if (any(vapply(models, inherits, logical(1), "spicy_screen"))) {
    spicy_abort(
      c(
        "Token `\"vif\"` in `show_columns` is not available for a table of univariable models or of several outcomes.",
        "i" = "The variance inflation factor compares the predictors of one model: ask for it in `table_regression()`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  pooled <- rep_len(pooled, length(models))
  ok <- !pooled &
    vapply(models, .fit_class, character(1)) %in% .VIF_CLASSES
  if (all(ok)) {
    return(invisible(NULL))
  }
  available <- paste0(
    "It is computed for `lm`, `glm`, `MASS::glm.nb()`, `lmer`, `glmer`, ",
    "`glmmTMB`, `lme`, `polr`, `clm`, `coxph` and `survreg` fits."
  )
  if (!any(ok)) {
    spicy_abort(
      c(
        sprintf(
          "Token `\"vif\"` in `show_columns` is not available for %s.",
          .fit_classes_label(models)
        ),
        "i" = available,
        "i" = "Drop the token from `show_columns`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  spicy_warn(
    c(
      sprintf(
        "The VIF is not computed for %s: %s cells are left empty.",
        .fmt_and(vapply(
          which(!ok),
          function(i) {
            .reg_model_tag(
              models,
              i,
              panel,
              detail = if (pooled[[i]]) "fitted on imputed data"
            )
          },
          character(1)
        )),
        if (sum(!ok) > 1L) "their" else "its"
      ),
      "i" = available
    ),
    class = "spicy_undefined_stat"
  )
  invisible(NULL)
}

# The mean model of `fit`: its terms, its coefficients, their covariance
# (the model's own), its design and the term of each coefficient. A coxph
# has no design here: its `assign` list gives the terms without the data.
# The covariance may hold more parameters than the coefficients (thresholds,
# scale): the caller picks the block of the coefficients by name.
.vif_mean_model <- function(fit) {
  x <- NULL
  if (inherits(fit, "clm")) {
    trm <- fit$terms
    x <- stats::model.matrix(fit)$X
    b <- fit$beta
    V <- stats::vcov(fit)
  } else if (inherits(fit, "glmmTMB")) {
    trm <- stats::terms(
      stats::formula(fit, fixed.only = TRUE, component = "cond")
    )
    x <- glmmTMB::getME(fit, "X")
    b <- glmmTMB::fixef(fit)$cond
    V <- stats::vcov(fit)$cond
  } else if (inherits(fit, "merMod")) {
    trm <- stats::terms(fit)
    x <- lme4::getME(fit, "X")
    b <- lme4::fixef(fit)
    V <- .merMod_vcov(fit)
  } else if (inherits(fit, "lme")) {
    trm <- stats::terms(fit)
    data <- .nlme_get_data(fit)
    if (is.null(data)) {
      stop("the data of the lme cannot be found", call. = FALSE)
    }
    x <- stats::model.matrix(trm, data, contrasts.arg = fit$contrasts)
    b <- nlme::fixef(fit)
    V <- stats::vcov(fit)
  } else {
    trm <- stats::terms(fit)
    if (!inherits(fit, "coxph")) {
      x <- stats::model.matrix(fit)
    }
    b <- stats::coef(fit)
    V <- .model_own_vcov(fit, names(b))
  }
  assign <- if (is.null(x)) {
    .coef_term_assign(fit, b)
  } else {
    attr(x, "assign")[match(names(b), colnames(x))]
  }
  if (inherits(fit, "survreg")) {
    # The design numbers the terms without strata() and cluster(), which
    # terms() keeps: back to the numbers of terms().
    out <- c(
      survival::untangle.specials(trm, "strata", 1L)$terms,
      survival::untangle.specials(trm, "cluster", 1:10)$terms
    )
    kept <- setdiff(seq_along(attr(trm, "order")), out)
    assign <- c(0L, kept)[assign + 1L]
  }
  list(terms = trm, x = x, b = b, V = as.matrix(V), assign = assign)
}

# The terms of `trm` that take part in an interaction: the interactions
# and every term whose variables one of them holds.
.vif_interacting <- function(trm) {
  has <- attr(trm, "factors") > 0
  order <- attr(trm, "order")
  vapply(
    seq_along(order),
    function(j) {
      any(vapply(
        which(order > 1L),
        function(k) all(has[has[, j], k]),
        logical(1)
      ))
    },
    logical(1)
  )
}

# The VIF of each term of `fit`: a data frame of one row per coefficient
# that has one (`term`, `estimate`, `df`), whether a term takes part in an
# interaction, and the reason when the model has no VIF at all.
.vif_of_fit <- function(fit) {
  none <- function(reason) list(reason = reason, interaction = FALSE)
  m <- tryCatch(.vif_mean_model(fit), error = function(e) NULL)
  if (is.null(m)) {
    return(none("the data of the model cannot be found"))
  }
  # polr, clm and coxph have no intercept among their coefficients: the
  # thresholds or the baseline hazard stand for it.
  if (
    !"(Intercept)" %in% names(m$b) && !inherits(fit, c("polr", "clm", "coxph"))
  ) {
    return(none("the model has no intercept"))
  }
  # An aliased coefficient is NA, or its column is dropped from the
  # coefficients (polr) or from the design (lme4).
  if (
    anyNA(m$b) ||
      !all(setdiff(colnames(m$x), "(Intercept)") %in% names(m$b)) ||
      length(attr(m$x, "col.dropped")) > 0L
  ) {
    return(none("the model has an aliased coefficient"))
  }
  on <- m$assign > 0L
  asgn <- m$assign[on]
  nm <- names(m$b)[on]
  terms_k <- unique(asgn)
  if (length(terms_k) < 2L) {
    return(none("the model has fewer than two terms"))
  }
  V <- m$V[nm, nm, drop = FALSE]
  # The logarithm of the determinant of a block of the correlation matrix.
  log_det <- function(R, i) {
    2 * sum(log(diag(chol(R[i, i, drop = FALSE]))))
  }
  log_gvif <- tryCatch(
    {
      R <- V / tcrossprod(sqrt(diag(V)))
      all <- log_det(R, seq_along(asgn))
      vapply(
        terms_k,
        function(k) log_det(R, asgn == k) + log_det(R, asgn != k) - all,
        numeric(1)
      )
    },
    error = function(e) NULL
  )
  if (is.null(log_gvif)) {
    return(none("the covariance matrix of the coefficients is singular"))
  }
  df <- tabulate(asgn)[terms_k]
  inter <- .vif_interacting(m$terms)[terms_k]
  at <- match(asgn, terms_k)
  shown <- !inter[at]
  list(
    rows = data.frame(
      term = nm[shown],
      estimate = exp(log_gvif / df)[at][shown],
      df = as.numeric(df[at][shown])
    ),
    interaction = any(inter)
  )
}

# `frame` with the VIF rows of `fit`, each on the label of its coefficient,
# when the table asks for them. A model without VIF says why, in a warning
# that names it by `who`, NULL in a table of one model.
.attach_vif_to_frame <- function(frame, fit, show_columns, who = NULL) {
  if (!"vif" %in% show_columns || !.fit_class(fit) %in% .VIF_CLASSES) {
    return(frame)
  }
  v <- .vif_of_fit(fit)
  if (!is.null(v$reason)) {
    spicy_warn(
      c(
        sprintf(
          "The VIF%s is not computed: %s.",
          if (is.null(who)) "" else paste(" of", who),
          v$reason
        ),
        "i" = "Its cells are left empty."
      ),
      class = "spicy_undefined_stat"
    )
    return(frame)
  }
  frame$info$extras$vif_interaction <- v$interaction
  cf <- frame$coefs
  b <- cf[cf$estimate_type == "B" & !cf$is_ref, , drop = FALSE]
  # A coefficient without a B row in the frame has no row to label.
  v$rows <- v$rows[v$rows$term %in% b$term, , drop = FALSE]
  at <- match(v$rows$term, b$term)
  rows <- b[at, c("term", "parent_var", "label", "factor_level_pos", "is_ref")]
  rows$estimate_type <- rep("vif", length(at))
  rows$estimate <- v$rows$estimate
  rows$df <- v$rows$df
  frame$coefs <- .rbind_union(cf, rows)
  frame
}
