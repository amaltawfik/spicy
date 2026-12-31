# Cluster-robust variance of glmmTMB fits, through glmmTMB's own
# sandwich (glmmTMB::sandwich(), glmmTMB >= 1.1.15).
#
# A mixed model has no per-observation score: the observations of a
# cluster share its random effects, and the marginal log-likelihood is a
# sum over clusters only. glmmTMB's estfun() returns ONE score row per
# cluster -- the gradient of the cluster's contribution to the Laplace
# marginal log-likelihood, obtained by zeroing the weights of the other
# clusters and retaping the TMB object -- and sandwich() is
# bread %*% meat %*% bread, the bread the inverse Hessian of ALL the
# fixed parameters (vcov(full = TRUE)), the meat the cross-product of
# the scores, with no finite-sample factor: CR0, which equals
# sandwich::vcovCL(type = "HC0", cadjust = FALSE) on a fit without
# random effects (pinned in test-vcov_glmmTMB.R). CR1 is that matrix
# times G/(G-1), G the number of clusters: the CR1 spicy computes for
# its vcovCL() classes (type = "HC0", cadjust = TRUE), and
# clubSandwich's. Per-cluster scores leave nothing for the CR2 and CR3
# corrections to work on (no residuals, no hat values), and HC* -- one
# score per observation -- does not exist for this class.
#
# What spicy checks rather than trusts:
#   * every random-effect group sits within one cluster, so the cluster
#     contributions are independent and add up to the likelihood. The
#     default cluster is the coarsest grouping factor that contains all
#     the others. glmmTMB's own default, getGroups(), is the FIRST
#     factor of the flist, the finest level of a nested design, which
#     cuts through the coarser groups (glmmTMB then only warns). Crossed
#     random effects have no such factor. glmmTMB's warning that the
#     cluster log-likelihoods do not add up is turned into an error: the
#     matrix that comes with it is wrong;
#   * there are at least two clusters. A single cluster holds the score
#     of the whole sample, 0 at the estimates: CR0 came out near 0
#     (SE 1e-7 on a Poisson GLMM, 2026-11-04) and CR1 is undefined;
#   * the fit is ML (glmmTMB has no sandwich for REML) and not of the
#     ordinal family (its sandwich does not cover the cut-points);
#   * glmmTMB >= 1.1.15. Up to 1.1.14, estfun() left the TMB object at
#     its last per-cluster state, and predict() shifted afterwards.
#     1.1.15 restores the parameters it saved, but saves them after a
#     call to obj$fn() and leaves last.par1 / value.best out: on a fresh
#     fit, marginaleffects' predictions still moved by 1e-3 (measured
#     2026-10-14, glmmTMB 1.1.15.2). spicy saves and restores that state
#     itself, so the user's fit, and the AME computed after the
#     sandwich, are untouched.

.GLMMTMB_SANDWICH_MIN_VERSION <- "1.1.15"

# A REML fit or one of the ordinal family, where glmmTMB's sandwich does
# not apply: the predicate of the glmmTMB cell of .REG_VCOV.
.glmmTMB_no_sandwich <- function(fit) {
  is_reml_glmmTMB_fit(fit) || .glmmTMB_is_ordinal(fit)
}

# The refusal, with its reason, for a token a glmmTMB fit does not
# support. Shared by the public gate and the compute path; `call` is the
# function the user called, so the error names it.
.glmmTMB_refuse_vcov <- function(fit, type, call = rlang::caller_env()) {
  why <- if (identical(type, .KR_VCOV)) {
    c("i" = .kr_lmer_only)
  } else if (is_reml_glmmTMB_fit(fit)) {
    c(
      "i" = "glmmTMB's sandwich is defined for maximum-likelihood fits only.",
      "i" = "Refit with `REML = FALSE` to use `vcov = \"CR0\"` or `\"CR1\"`."
    )
  } else if (.glmmTMB_is_ordinal(fit)) {
    c(
      "i" = paste0(
        "glmmTMB's sandwich does not cover the cut-points of the ",
        "ordinal family."
      )
    )
  } else if (type %in% c("CR2", "CR3")) {
    c(
      "i" = paste0(
        "glmmTMB's sandwich has one score per cluster, the gradient of the ",
        "cluster's marginal log-likelihood: with no residuals and no hat ",
        "values, the CR2 and CR3 corrections cannot be formed."
      ),
      "i" = "Use `vcov = \"CR0\"` or `\"CR1\"`."
    )
  } else if (startsWith(type, "HC")) {
    c(
      "i" = paste0(
        "Observations that share random effects have no scores of their ",
        "own, so there is no per-observation (HC) sandwich."
      ),
      "i" = paste0(
        "Use `vcov = \"CR0\"` or `\"CR1\"`, clustered by default on the ",
        "top-level grouping factor."
      )
    )
  } else {
    c(
      "i" = "This class supports `vcov = \"classical\"`, `\"CR0\"` and `\"CR1\"`."
    )
  }
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` is not available for this `glmmTMB` fit.", type),
      why
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# Every random-effect grouping factor of the fit (conditional,
# zero-inflation and dispersion components), once per name.
.glmmTMB_grouping_factors <- function(fit) {
  fl <- do.call(
    c,
    lapply(names(.GLMMTMB_RE_PARS), function(part) {
      as.list(.glmmTMB_flist(fit, part))
    })
  )
  fl[!duplicated(names(fl))]
}

# TRUE when every level of `inner` sits within one level of `outer`.
.glmmTMB_nested_in <- function(inner, outer) {
  pairs <- unique(cbind(as.integer(inner), as.integer(outer)))
  !anyDuplicated(pairs[, 1L])
}

# The cluster of the sandwich, as a factor, with the name the footer
# gives it: the user's cluster when there is one (its name is the
# caller's), else the coarsest grouping factor that contains all the
# others. Refuses a smooth, a cluster that cuts through a random-effect
# group, and crossed random effects without a cluster. `type` is the
# requested token, named in the messages.
.glmmTMB_cluster <- function(fit, cluster = NULL, type = "CR0") {
  smooths <- unlist(lapply(names(.GLMMTMB_RE_PARS), function(part) {
    .glmmTMB_smooth_names(fit, part)
  }))
  if (length(smooths) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` is not available for this `glmmTMB` fit.",
          type
        ),
        "x" = sprintf(
          paste0(
            "All the rows share the coefficients of %s: the likelihood does ",
            "not split into independent clusters."
          ),
          paste0("`", unique(smooths), "`", collapse = ", ")
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  groups <- .glmmTMB_grouping_factors(fit)
  if (!is.null(cluster)) {
    .check_cluster_length(fit, cluster)
    .check_cluster_no_na(fit, cluster)
    cl <- factor(cluster)
    cut <- !vapply(groups, .glmmTMB_nested_in, logical(1), outer = cl)
    if (any(cut)) {
      spicy_abort(
        c(
          "`cluster` does not contain the random effects of this `glmmTMB` fit.",
          "x" = sprintf(
            paste0(
              "Levels of %s fall in more than one cluster: the cluster ",
              "contributions to the likelihood are not independent."
            ),
            paste0("`", names(groups)[cut], "`", collapse = ", ")
          ),
          "i" = paste0(
            "Cluster by a variable within which every random-effect group ",
            "sits, or leave `cluster` unset to use the top-level grouping ",
            "factor."
          )
        ),
        class = "spicy_unsupported_vcov"
      )
    }
    return(list(cluster = cl, name = NA_character_))
  }
  if (length(groups) == 0L) {
    spicy_abort(
      c(
        sprintf("`vcov = \"%s\"` requires `cluster` to be specified.", type),
        "i" = paste0(
          "This `glmmTMB` fit has no random effects, so there is no ",
          "grouping factor to cluster by default."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  contains_all <- vapply(
    groups,
    function(f) all(vapply(groups, .glmmTMB_nested_in, logical(1), outer = f)),
    logical(1)
  )
  if (!any(contains_all)) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` has no default cluster for this `glmmTMB` fit.",
          type
        ),
        "x" = sprintf(
          paste0(
            "The random effects are crossed (%s): no grouping factor ",
            "contains the others, so the likelihood does not split into ",
            "independent clusters."
          ),
          paste0("`", names(groups), "`", collapse = ", ")
        ),
        "i" = paste0(
          "Pass a `cluster` within which every random-effect group sits, ",
          "if the design has one."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  top <- groups[contains_all]
  pick <- which.min(vapply(top, nlevels, integer(1)))
  list(cluster = factor(top[[pick]]), name = names(top)[pick])
}

# G, the clusters of the factor `cl` that hold an observation: factor()
# has dropped the unused levels, and a cluster whose rows all have a
# weight of zero is not counted, so G is that of the fit without those
# rows (R/vcov.R, .zero_weight_rows()). The G of CR1 and of
# `df = "clusters"`.
.glmmTMB_cluster_count <- function(fit, cl) {
  zw <- .zero_weight_rows(fit)
  if (is.null(zw) || length(zw) != length(cl)) {
    return(nlevels(cl))
  }
  length(unique(cl[!zw]))
}

# The grouping factors `df = "clusters"` would choose among without
# `cluster` (decision of 2026-12-18): with one, G is its number of groups,
# the default cluster of CR0 and CR1; with several, crossed or nested,
# or in the zero-inflation or dispersion part, the user says which one.
.glmmTMB_df_cluster_groups <- function(fit) {
  names(.glmmTMB_grouping_factors(fit))
}

# The cluster sandwich of every fixed parameter of a glmmTMB fit
# (glmmTMB::sandwich(full = TRUE)): the conditional coefficients under
# their own names, the zero-inflation and dispersion ones as "zi~<term>"
# and "disp~<term>", then the random-effect parameters. CR0 is glmmTMB's
# matrix, CR1 that matrix times G/(G-1). One computation serves the
# coefficient rows, the component blocks, the AME and the nested Wald
# test (the frame stores it in info$vcov_matrix).
.glmmTMB_cluster_robust_vcov <- function(fit, type, cluster = NULL) {
  if (
    !type %in% c("CR0", "CR1") ||
      !type %in% .reg_vcov_values("glmmTMB", fit)
  ) {
    .glmmTMB_refuse_vcov(fit, type)
  }
  .spicy_require(
    "glmmTMB",
    sprintf("`vcov = \"%s\"` for a `glmmTMB` fit", type),
    min = .GLMMTMB_SANDWICH_MIN_VERSION,
    info = paste0(
      "Earlier versions leave the fitted model altered by the ",
      "sandwich computation: its later predictions shift."
    ),
    # The class the AME path re-raises (.attach_ame_to_frame_coefs()):
    # a refusal, not a computation to degrade.
    class = "spicy_unsupported_vcov"
  )
  cl <- .glmmTMB_cluster(fit, cluster, type)$cluster
  # At least two clusters (see the header).
  G <- .glmmTMB_cluster_count(fit, cl)
  if (G < 2L) {
    .abort_single_cluster(type)
  }
  env <- fit$obj$env
  state <- .glmmTMB_state(env)
  on.exit(list2env(state, envir = env), add = TRUE)
  not_nested <- FALSE
  V <- tryCatch(
    withCallingHandlers(
      .glmmTMB_sandwich(fit, cl),
      warning = function(w) {
        msg <- conditionMessage(w)
        if (grepl("log-likelihoods of the clusters", msg, fixed = TRUE)) {
          not_nested <<- TRUE
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) .abort_vcov_failed(type, e, "glmmTMB::sandwich()")
  )
  if (not_nested) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` could not be computed for this `glmmTMB` fit.",
          type
        ),
        "x" = paste0(
          "The cluster log-likelihoods do not add up to the likelihood of ",
          "the model: the random effects are not nested in the clusters."
        ),
        "i" = "Cluster by a variable within which every random-effect group sits."
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  if (identical(type, "CR1")) {
    V <- V * (G / (G - 1))
  }
  V
}

# What the functions of the TMB object of a fit change when they are called,
# to be put back: predict() reads it.
.glmmTMB_state <- function(env) {
  kept <- c(
    "par",
    "parameters",
    "last.par",
    "last.par.best",
    "last.par.ok",
    "last.par1",
    "last.par2",
    "value.best"
  )
  mget(intersect(kept, ls(env)), envir = env)
}

# glmmTMB::sandwich(full = TRUE) as .glmmTMB_vcov() gives a variance. glmmTMB
# up to 1.1.15.2 names the scores of the estimated parameters after all of
# them, and stops on a fit that does not estimate one, an aliased coefficient
# or one that `map` holds: the product is then formed here. Later versions
# leave the aliased coefficient out.
.glmmTMB_sandwich <- function(fit, cl) {
  V <- tryCatch(
    glmmTMB::sandwich(fit, full = TRUE, cluster = cl),
    error = function(e) {
      B <- stats::vcov(fit, full = TRUE, include_nonest = FALSE)
      if (nrow(B) == length(.glmmTMB_ranks(fit)) || anyNA(diag(B))) {
        stop(e)
      }
      M <- glmmTMB::meatHC(fit, full = TRUE, cluster = cl, rawnames = TRUE)
      structure(B %*% M %*% B, dimnames = dimnames(B))
    }
  )
  .glmmTMB_vcov(fit, V)
}

# The variance of the parameters of a glmmTMB fit: the coefficients of the mean
# under their names, those of the zero-inflation and of the dispersion as
# "zi~<term>" and "disp~<term>", then the variance parameters, "theta_1" and
# so on, and those of the family. NA for a parameter that is not estimated, and
# one variance for those `map` makes equal. `V` is that of the estimated
# parameters, in the order TMB holds them.
#
# vcov() names V in the order of the design. TMB orders the parameters of a
# part under `map` by the levels of its factor: with the labels
# c("b", "a", NA), vcov(), and summary() with it, exchange two standard errors
# (glmmTMB 1.1.15.2).
.glmmTMB_vcov <- function(fit, V = NULL) {
  V <- V %||% stats::vcov(fit, full = TRUE, include_nonest = FALSE)
  at <- .glmmTMB_ranks(fit)
  structure(
    unname(V)[at, at, drop = FALSE],
    dimnames = list(names(at), names(at))
  )
}

# For each parameter of a glmmTMB fit, named as in .glmmTMB_vcov(), its rank
# among those the fit estimated, in the order of unlist(fixef()) and then of
# the others. TMB holds them part by part and, in a part under `map`, by the
# levels of its factor: those of one level are one parameter. NA for a
# parameter that is not estimated, an aliased coefficient or one held by
# `map`, that of the user or that of glmmTMB (the intercept of the ordinal
# family, `dispformula = ~0`).
.glmmTMB_ranks <- function(fit) {
  b <- glmmTMB::fixef(fit)[c("cond", "zi", "disp")]
  parts <- c("theta", "thetazi", "thetadisp", "psi")
  # `map` has one entry per column of the design, which has lost the aliased
  # ones.
  own <- c(
    lapply(b, function(x) !is.na(x)),
    lapply(lengths(fit$obj$env$parList()[parts]), rep, x = TRUE)
  )
  names(own) <- c("beta", "betazi", "betadisp", parts)
  rank <- integer()
  for (part in names(own)) {
    at <- rep(NA_integer_, length(own[[part]]))
    map <- fit$obj$env$map[[part]]
    at[own[[part]]] <- if (is.null(map)) {
      seq_len(sum(own[[part]]))
    } else {
      as.integer(factor(map))
    }
    rank <- c(rank, max(0L, rank, na.rm = TRUE) + at)
  }
  others <- lengths(own)[-(1:3)]
  names(rank) <- c(
    paste0(rep(c("", "zi~", "disp~"), lengths(b)), unlist(lapply(b, names))),
    paste(rep(names(others), others), sequence(others), sep = "_")
  )
  rank
}

# The AME table of a glmmTMB fit under the matrix `vc`, a robust one or that
# of the fit when insight would alter it (.altered_by_insight()).
# marginaleffects takes only TRUE / FALSE / "HC0" as the `vcov` of a
# glmmTMB fit (a matrix is refused), so the matrix goes through the
# Jacobian avg_slopes() returns: se = sqrt(diag(J V J')), the delta
# method avg_slopes() applies to a matrix it accepts. The Jacobian's
# columns are "cond~<term>", "zi~<term>", "disp~<term>"; the sandwich
# names the conditional ones without the prefix.
.glmmTMB_ame_robust <- function(ame_table, vc, ci_level) {
  J <- .ame_jacobian(ame_table)
  key <- sub("^cond~", "", colnames(J))
  var <- rowSums((J %*% vc[key, key, drop = FALSE]) * J)
  .ame_hold_no_se(ame_table$term, ifelse(var < 0, "negative", NA))
  se <- sqrt(ifelse(var < 0, NA, var))
  crit <- stats::qnorm(1 - (1 - ci_level) / 2)
  ame_table$std.error <- se
  ame_table$statistic <- ame_table$estimate / se
  ame_table$p.value <- 2 * stats::pnorm(-abs(ame_table$statistic))
  ame_table$conf.low <- ame_table$estimate - crit * se
  ame_table$conf.high <- ame_table$estimate + crit * se
  ame_table
}
