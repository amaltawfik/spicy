# sandwich : estfun.multinom() ignore l'argument contrasts de l'ajustement

- **Cible** : sandwich 3.1-3 (CRAN), nnet 7.3-21, R 4.6.2
- **Canal** : courriel au mainteneur, Achim Zeileis, à l'adresse de sa page
  personnelle, comme le 2026-10-10, plutôt que l'issue Codeberg (BugReports).
- **Envoyé** : 2026-12-27, par Amal depuis sa boîte, texte ci-dessous
- **Statut** : envoyé, réponse attendue
- **Côté spicy** : depuis le 2026-12-19, la variance par grappes d'un
  `multinom` ajusté avec l'argument `contrasts` est refusée, avec le
  remède (`.refuse_multinom_design()`, R/regression_frame_multinom.R).
  À la correction en amont : relâcher ce refus pour la variance par
  grappes dans le même commit.
- **Vérifications, refaites le 2026-12-27** : ligne 315 de R/estfun.R lue
  dans le tarball CRAN et sur la branche main de Codeberg (236eedb5),
  identiques ; absence de méthode `model.matrix()` pour `multinom`
  vérifiée par getS3method avec nnet chargé ; l'issue Codeberg n° 13
  (2026-12-07, ouverte) porte sur les poids de la même méthode, ligne
  319, pas sur les contrastes ; le bloc de code exécuté tel qu'écrit ; la
  ligne proposée appliquée seule à une copie de la méthode.

---

```
Subject: sandwich 3.1-3: estfun.multinom() ignores the contrasts argument of the fit

Dear Professor Zeileis,

This is a second report, separate from my email on the offset of polr and clm fits.

estfun.multinom() (R/estfun.R, line 315) builds the model matrix with model.matrix(x). nnet has no model.matrix() method for multinom fits, so the default method rebuilds the matrix without the contrasts argument of the call. When that argument was used, the scores are those of another coding, and sandwich() is wrong without a message. The line is the same on the main branch on Codeberg today. Issue #13 there reports the weights of the same method (line 319), which is a separate problem.

library(nnet)
library(sandwich)
d <- MASS::birthwt
d$race <- factor(d$race)
d$smoke <- factor(d$smoke)
d2 <- d
contrasts(d2$smoke) <- "contr.sum"
m1 <- multinom(race ~ smoke, d, contrasts = list(smoke = "contr.sum"), Hess = TRUE, reltol = 1e-14, trace = FALSE)
m2 <- multinom(race ~ smoke, d2, Hess = TRUE, reltol = 1e-14, trace = FALSE)
all.equal(coef(m1), coef(m2))  # TRUE
all.equal(vcov(m1), vcov(m2))  # TRUE
cbind(argument = sqrt(diag(sandwich(m1))), column = sqrt(diag(sandwich(m2))))
#                argument    column
# 2:(Intercept) 0.2153410 0.2260852
# 2:smoke1      0.1287015 0.2260852
# 3:(Intercept) 0.1929892 0.1893893
# 3:smoke1      0.1077210 0.1893893

m1 and m2 are the same model. The sum coding is given as an argument of the call in m1 and as an attribute of the column in m2. The scores of m1 also sum to zero, so that check does not show the problem.

A fix: the fit stores its contrasts, and line 315 can pass them on.

  xmat <- model.matrix(terms(x), model.frame(x), contrasts.arg = x$contrasts)

With this line in a copy of the method, the first column above equals the second, and the scores of m2 do not change.

Hess = TRUE matters in this example. Without it, vcov() of nnet rebuilds the model matrix in the same way and is wrong too. That part is in nnet.

This report was prepared with the help of an AI assistant. The source line was checked in the sandwich 3.1-3 tarball and on the main branch, and the numbers come from running the code above on my machine (R 4.6.2, nnet 7.3-21), with the CRAN method and with a patched copy.

With my thanks for sandwich,

Amal Tawfik
```

À la fermeture : noter la version de sandwich corrigée dans l'en-tête et
relâcher le refus côté spicy dans le même commit.
