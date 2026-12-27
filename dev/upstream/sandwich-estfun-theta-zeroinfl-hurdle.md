# sandwich : estfun() des zeroinfl et hurdle binomiaux négatifs omet le score de log(θ)

- **Cible** : sandwich 3.1-3 (CRAN), pscl 1.5.9, R 4.6.2. Les méthodes
  `estfun()` et `bread()` de `zeroinfl` et `hurdle` sont dans sandwich,
  pas dans pscl.
- **Canal** : courriel au mainteneur, Achim Zeileis, à l'adresse de sa page
  personnelle, comme le 2026-10-10, plutôt que l'issue Codeberg (BugReports).
- **Envoyé** : 2026-12-27, par Amal depuis sa boîte, texte ci-dessous
- **Statut** : envoyé, réponse attendue. Aucun correctif proposé : rendre
  log(θ) dans `estfun()` change la dimension de la matrice rendue, choix
  de conception du mainteneur.
- **Côté spicy** : toute variance HC ou CR est refusée pour les `zeroinfl`
  et `hurdle` binomiaux négatifs, avec renvoi vers glmmTMB
  (dev/decisions/2026-11-04-sandwich-glmmtmb-pscl.md, décision 3).
  Poisson et géométrique gardent CR1. À la correction en amont : relâcher
  le refus dans le même commit.
- **Vérifications, refaites le 2026-12-27** : R/estfun.R 183 et 257,
  R/bread.R 74-82 (77-85 sur la branche main de Codeberg, 236eedb5),
  man/vcovCL.Rd 238-244, pscl 1.5.9 R/zeroinfl.R 422-433 et R/hurdle.R
  337-345 lus dans les tarballs CRAN ; aucune occurrence de estfun, bread
  ni sandwich dans R/ ni dans le NAMESPACE de pscl ; aucune issue ni PR
  Codeberg sur ce défaut ; le bloc de code exécuté tel qu'écrit, et
  chaque nombre des phrases qui le suivent recalculé dans la même
  session.
- **Non affirmé** : ni le sens de l'écart en général (une seule base de
  données), ni l'effet sur l'exemple InstInnovation de l'aide de
  `vcovCL()`, non calculé.

---

```
Subject: sandwich 3.1-3: estfun() for negative-binomial zeroinfl and hurdle fits omits the score of log(theta)

Dear Professor Zeileis,

This is a third report, separate from my two emails on estfun() for polr, clm and multinom fits. It has no patch, because the fix is a design choice.

In sandwich 3.1-3, estfun.zeroinfl() and estfun.hurdle() (R/estfun.R, lines 257 and 183) return the scores of the count and zero coefficients only. With dist = "negbin", pscl also estimates log(theta), and bread.zeroinfl() and bread.hurdle() (R/bread.R, lines 74-82) use x$vcov, which pscl 1.5.9 takes from the inverse of the full Hessian before dropping the log(theta) row and column (R/zeroinfl.R, lines 422-433, and R/hurdle.R, lines 337-345). The bread accounts for theta and the meat has no theta score, so vcovCL() is not the full sandwich of the model.

On Salamanders (glmmTMB), clustered by site (23 sites), without small-sample correction:

library(pscl)
library(sandwich)
library(numDeriv)
data(Salamanders, package = "glmmTMB")
d <- Salamanders
m <- zeroinfl(count ~ spp + mined | mined, data = d, dist = "negbin")
ncol(estfun(m))  # 10: count and zero coefficients, no log(theta) column

# Full sandwich from the zeroinfl log-likelihood in (beta, gamma, log(theta))
X <- model.matrix(m, model = "count")
Z <- model.matrix(m, model = "zero")
kx <- ncol(X); kz <- ncol(Z)
ll_i <- function(p) {
  mu <- exp(drop(X %*% p[1:kx]))
  pz <- plogis(drop(Z %*% p[kx + 1:kz]))
  th <- exp(p[kx + kz + 1])
  ifelse(d$count == 0,
         log(pz + (1 - pz) * dnbinom(0, size = th, mu = mu)),
         log(1 - pz) + dnbinom(d$count, size = th, mu = mu, log = TRUE))
}
p <- c(coef(m), log(m$theta))
sum(ll_i(p)) - logLik(m)                      # 0
B <- solve(-hessian(function(p) sum(ll_i(p)), p))
U <- rowsum(jacobian(ll_i, p), as.character(d$site))
V_full <- B %*% crossprod(U) %*% B            # CR0, 23 sites

se_vcovCL <- sqrt(diag(vcovCL(m, cluster = d$site, type = "HC0", cadjust = FALSE)))
se_full <- sqrt(diag(V_full))[1:(kx + kz)]
round(cbind(vcovCL = se_vcovCL, full = se_full), 3)[c("count_minedno", "zero_(Intercept)", "zero_minedno"), ]
#                  vcovCL  full
# count_minedno     0.171 0.180
# zero_(Intercept)  0.485 0.368
# zero_minedno      2.504 1.166

# The same model in glmmTMB: same log-likelihood, full sandwich
library(glmmTMB)
g <- glmmTMB(count ~ spp + mined, ziformula = ~ mined, data = d, family = nbinom2)
logLik(g)                                     # -827.0008, as logLik(m)
round(sqrt(diag(glmmTMB::sandwich(g, full = TRUE, cluster = d$site)))[c("minedno", "zi~(Intercept)", "zi~minedno")], 3)
#        minedno zi~(Intercept)     zi~minedno
#          0.180          0.368          1.166

The ten columns of estfun(m) equal the numerical scores of the coefficients (to 7e-10), and the numerical sandwich with the log(theta) score removed from the meat reproduces the vcovCL() standard errors (to 7e-6). The missing column is the whole difference. The full numerical sandwich agrees with glmmTMB::sandwich(full = TRUE) on all ten coefficients (to 3e-5). The methods are the same on the main branch on Codeberg today.

For hurdle(count ~ spp + mined | mined, dist = "negbin"), with its binomial zero hurdle, the zero rows are unaffected and the count rows differ by up to 7% (count_(Intercept): 0.2375 against 0.2547 for the full sandwich and for truncated_nbinom2 in glmmTMB, same log-likelihood -854.695).

The full Hessian is kept in the fitted object (m$optim$hessian, 11 x 11 here, whose inverse gives m$vcov exactly on the coefficients), so the log(theta) row and column of the bread are available.

In my package spicy, which builds regression tables, I now refuse cluster-robust standard errors for negative-binomial zeroinfl() and hurdle() fits and point users to glmmTMB. The help page of vcovCL() fits a negative-binomial hurdle() on InstInnovation. I have not checked its numbers.

This report was prepared with the help of an AI assistant. The source lines were checked in the CRAN tarballs of sandwich 3.1-3 and pscl 1.5.9, and the numbers come from running the code above on my machine (R 4.6.2, glmmTMB 1.1.15.2, numDeriv 2016.8-1.1).

With my thanks for sandwich, and my best wishes for the new year,

Amal Tawfik
```

À la fermeture : noter la version de sandwich corrigée dans l'en-tête et
relâcher le refus côté spicy dans le même commit.
