# sandwich : estfun() d'un polr et d'un clm oublie l'offset

- **Cible** : sandwich 3.1-3 (CRAN), MASS 7.3-66, ordinal 2026.7-26, R 4.6.2
- **Canal** : courriel au mainteneur, Achim Zeileis, à l'adresse de sa page
  personnelle, comme le 2026-10-10, plutôt que l'issue Codeberg (BugReports).
- **Envoyé** : 2026-12-27, par Amal depuis sa boîte, texte ci-dessous
- **Statut** : envoyé, réponse attendue
- **Côté spicy** : jusqu'à la 0.14.1, les variances par grappes d'un `polr`
  ou d'un `clm` avec offset passaient par ces scores et étaient fausses.
  Depuis le 2026-12-27 (`.cumulative_offset_estfun()`, R/vcov.R), spicy
  calcule les scores lui-même quand l'ajustement a un offset, avec les
  formules de sandwich appliquées à Xβ + offset. Fiche
  dev/decisions/2026-12-27-offset-variance-robuste.md.
- **Vérifications, refaites le 2026-12-27** : lignes 96 et 134 de
  R/estfun.R lues dans le tarball CRAN et sur la branche main de Codeberg
  (236eedb5), identiques ; offsets des méthodes zeroinfl et hurdle lus
  aux lignes 208, 228, 281 et 283 ; aucune issue ni PR Codeberg sur ce
  défaut (six issues, neuf PR lues) ; le bloc de code exécuté tel
  qu'écrit ; le correctif appliqué à une copie des deux méthodes dans la
  session, pas à une bibliothèque installée.

---

```
Subject: sandwich 3.1-3: estfun() for polr and clm fits leaves out the offset, fix tested

Dear Professor Zeileis,

Thank you again for the quick fix of bread.gam() in October. I have found another problem, in the scores of ordinal fits.

In sandwich 3.1-3, estfun.polr() and estfun.clm() (R/estfun.R, lines 96 and 134) compute the linear predictor as xmat %*% x$coefficients (x$beta for a clm), without the offset of the model. The fitted probabilities that both methods divide by include the offset, and the densities in lp do not. With an offset() in the formula the scores no longer sum to zero, and sandwich() and vcovCL() are wrong without a message. Both lines are the same on the main branch on Codeberg today.

library(MASS)
library(sandwich)
set.seed(1)
n <- 600
d <- data.frame(x = rnorm(n), o = runif(n, 0, 3))
d$y <- cut(0.8 * d$x + d$o + rlogis(n), c(-Inf, 0.5, 1.8, 3, Inf), letters[1:4], ordered_result = TRUE)
m0 <- polr(y ~ x, d, Hess = TRUE)
m1 <- polr(y ~ x + offset(o), d, Hess = TRUE)
round(colSums(estfun(m0)), 4)  # 3e-04 -9e-04 6e-04 -3e-04
round(colSums(estfun(m1)), 4)  # -10.4227 4.6606 -1.7403 3.4217
round(sqrt(diag(sandwich(m1))), 4)  # 0.1706 0.1707 0.0881 0.0646
ll_i <- function(par) {
  z <- c(-Inf, par[-1], Inf)
  eta <- par[1] * d$x + d$o
  k <- as.integer(d$y)
  log(plogis(z[k + 1] - eta) - plogis(z[k] - eta))
}
S <- numDeriv::jacobian(ll_i, c(coef(m1), m1$zeta))
B <- vcov(m1)
round(sqrt(diag(B %*% crossprod(S) %*% B)), 4)  # 0.0906 0.1008 0.0924 0.1101

The last line is the same sandwich formed with the numerical gradient of the log-likelihood of each observation. For x it gives 0.0906 where sandwich() gives 0.1706.

A fix: add the offset to xb, as the zeroinfl and hurdle methods of the same file do for theirs. After line 96, and after line 134 for the clm method:

  off <- model.offset(mf)
  if(!is.null(off)) xb <- xb + off

With these two lines in a copy of estfun.polr(), the scores of m1 equal the numerical gradient S above (largest difference 3.5e-10) and the standard errors are 0.0906, 0.1008, 0.0924 and 0.1101. The scores of m0 do not change. The same holds for estfun.clm(): for clm(y ~ x + offset(o), data = d) the column sums of the scores go from 4.66, -1.74, 3.42 (thresholds) and -10.42 (x) to less than 1e-13, and the largest difference to the numerical gradient is 1.7e-10.

This report was prepared with the help of an AI assistant. The source lines were checked in the sandwich 3.1-3 tarball and on the main branch, and the numbers come from running the code above on my machine (R 4.6.2, MASS 7.3-66, ordinal 2026.7-26), with the CRAN methods and with a patched copy of both.

With my thanks for sandwich,

Amal Tawfik
```

À la fermeture : noter la version de sandwich corrigée dans l'en-tête et
retirer `.cumulative_offset_estfun()` dans le même commit, une fois le
plancher de version relevé.
