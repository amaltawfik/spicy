# ADR 2026-12-17 — Poids nuls : effectifs et statistiques d'ajustement

**Statut** : décidé sous délégation le 17 décembre 2026 (lot `zw`), à
relire par Amal.

## Contexte

Une ligne de poids a priori nul reste dans le cadre du modèle sans être
une observation : `nobs()` de lm et glm l'écarte, mais plusieurs calculs
de spicy et plusieurs fonctions d'amont la comptent. La sonde du 17.12
(`dev/_source/2026-12-17/rapports/rows_audit_Z.md`) a comparé le tableau
d'un ajustement à poids nuls à celui du même modèle réajusté sans ces
lignes. La règle de ce lot : pour toute classe dont le moteur donne les
mêmes coefficients avec et sans ces lignes, les deux tableaux sont
égaux. Là où spicy ne peut pas rendre le nombre de l'ajustement propre,
il ne l'affiche pas (avertissement `spicy_fallback`) ou refuse l'appel.

Données des mesures ci-dessous : `MASS::birthwt` (189 lignes), poids 1 à
3, 8 lignes de poids nul plus les 4 lignes de la grappe 40, soit 12
lignes nulles, 177 observations et 39 grappes qui en ont une.

## Décisions

Deux outils communs dans `R/regression_extract.R` :
`.positive_weight_rows(w)` (NULL sans poids nul, de sorte qu'un
ajustement sans ligne nulle garde les valeurs du moteur sans aucun
changement) et `.bic_on_n(fit, n)` (BIC = −2 logLik + ddl × log(n), qui
rend `stats::BIC(fit)` lui-même sans poids nul).

### 1. RMSE (lm, glm, negbin, brglmFit)

Les résidus des lignes de poids positif, divisés par `nobs()`. Avant :
les 189 résidus sur 177. 717,33 → 703,09 sur les données ci-dessus, égal
à `sqrt(mean(e^2))` du réajustement. La RMSE reste non pondérée : c'est
la convention du package, hors de ce lot.

### 2. BIC

`stats:::logLik.glm` et `MASS:::logLik.negbin` posent
`attr(, "nobs") <- sum(!is.na(object$residuals))` ; lme4 prend
`nrow(object@frame)` ; glmmTMB compte les réponses non manquantes. Sous
poids nuls, le BIC vaut −2 logLik + ddl × log(n) avec le n de la table,
pour glm, negbin, glmer et glmmTMB. L'AICc dérivé du BIC
(`.aicc_from_ic()`) suit. Sans poids nul, `stats::BIC()` est appelé
tel quel (test au bit près).

Balayage de `grep -n "BIC(" R/` : lm (logLik.lm écarte déjà les poids
nuls), multinom (`nnet:::logLik.multinom` prend `nobs = sum(weights)`,
égal des deux côtés), betareg, polr, clm, clmm, pscl, nls, rlm et lmrob
sont égaux dans le balayage du test. ols, lrm et rq sont refusés. Un Glm
de rms prend le BIC de son jumeau glm sur le n du tableau (point 7). Les
autres
sites (`regression_frame_mgcv.R`, `_flexsurv_selection.R`,
`_survival.R`, `_svyglm.R`) relèvent de classes dont le moteur compte
les lignes (gam, selection) ou refuse les poids nuls (survie), ou dont
les poids sont un plan de sondage.

### 3. n de multinom et logistf

Les lignes de poids positif, au lieu de `nrow(fit$fitted.values)` et de
`length(fit$linear.predictors)`. 189 → 177. Le pseudo-R² de multinom
prend déjà `sum(weights)` et ne change pas ; logistf n'a pas d'AICc.

### 4. glmer et glmmTMB

n, groupes et BIC sur les lignes de poids positif : n 189 → 177, groupes
40 → 39 (une grappe dont toutes les lignes pèsent 0 n'est pas un
groupe), BIC glmer binomial 438,01 → 437,69. lmer n'est pas touché : lme4
ne traite pas un poids nul comme une ligne absente, ses coefficients
changent (mesuré : écart relatif jusqu'à 1,56).

R² de Nakagawa. L'écart vient de spicy : `.nakagawa_components()`
(`R/regression_frame.R`) prend la variance de la partie fixe sur toutes
les lignes du cadre, sans poids sauf pour la binomiale, que
`.nakagawa_trials()` pondère par les essais (une ligne de poids nul n'y
compte pas, mesuré égal au réajustement). Glmer Poisson à 8 lignes nulles : 0,0982 au lieu
de 0,0954 (marginal). Ce fichier n'est pas dans le lot ; les deux R² sont
donc omis sous poids nuls pour toute famille autre que la binomiale, avec
un avertissement `spicy_fallback` qui dit la cause, et seulement quand
la table les montre. Option écartée ici, proposée à l'intégration :
écarter les lignes de poids nul du prédicteur linéaire et des lignes de
Z dans `.nakagawa_components()` (quelques lignes, mais le chemin de
repli par `performance::r2_nakagawa()` resterait à vérifier famille par
famille).

### 5. R² ajusté d'ivreg

`AER:::summary.ivreg` prend `n <- NROW(res)`. Sous poids nuls, le R²
ajusté est recalculé par la même formule avec `nobs()` (177) et
`df.residual` (172, vérifié égal à celui du réajustement) : 0,0006 →
0,0644. Le paquet `ivreg` a la même ligne (`R/summary.ivreg.R`, lu sur
le miroir CRAN, non installé) ; la correction lit `fit$terms$regressors`
et `fit$df.residual`, que les deux paquets fournissent (lu, non exécuté
pour `ivreg`).

### 6. rq refusé

Les coefficients sont égaux avec et sans les lignes nulles (exécuté :
méthodes `br`, `fn`, `pfn`, `sfn`, écart au plus 2e-9 relatif ; `br`
à tau 0,25, 0,5, 0,75 : 0). Mais `summary.rq()` et `logLik.rq()`
comptent ces lignes : SE nid 2,111 au lieu de 2,221, ddl 184 au lieu de
173, AIC 3035,6 au lieu de 2860,1. Refus `spicy_unsupported` à l'entrée
du cadre, avec le compte des lignes, la raison et le remède. Option
écartée : recalculer SE et AIC sur les lignes positives, ce qui
reviendrait à réécrire `summary.rq()` pour cinq méthodes de variance.

### 7. rms : ols et lrm refusés, Glm tabulé

Même constat, exécuté avec rms appelé seul : coefficients égaux, mais
n = 189, Model L.R. d'ols 7,016 au lieu de 6,719, BIC de lrm 451,73 au
lieu de 451,60, SE de `robcov()` différentes de 4 à 30 %. Refus à
l'entrée des cadres d'ols et de lrm. `cph` refuse les poids nuls
lui-même.

Un Glm était d'abord refusé avec eux. Mesuré à l'intégration des lots
(carData::Mroz, 6 lignes de poids 0, binomiale et Poisson, code poussé) :
il est le glm qu'il est aussi, et seuls n (753 au lieu de 747) et le BIC
(975,695 au lieu de 975,663) comptaient ces lignes. Coefficients,
erreurs types, pseudo-R², AIC, log-vraisemblance et déviance sont ceux
du réajustement, comme sa matrice groupée et son AME (fiches des lots
grappes et AME). Le refus est levé pour cette classe : `.rms_nobs()`
compte les lignes de poids positif et le BIC passe par `.bic_on_n()`.
L'indice `g` de `fit$stats` compte aussi ces lignes, mais le tableau ne
le lit pas.

### 8. QIC et QICu d'un GEE

`geepack::QIC()` (1.3.13) somme la quasi-vraisemblance sans les poids
et écrit pour Gamma `-y/(mu - log(mu))`. Q est désormais calculé par
spicy, pondéré par les poids a priori, avec la formule de la famille
(McCullagh et Nelder 1989, tableau 9.1, p. 326 : gaussienne
−(y − μ)²/2, binomiale y log(μ/(1 − μ)) + log(1 − μ), Poisson
y log μ − μ, Gamma −y/μ − log μ). La dispersion y vaut 1, comme dans
geepack, et la somme porte sur les lignes de poids positif. Avec des
poids entiers, Q est celui des données où chaque ligne est répétée
autant de fois que son poids (exécuté pour les familles gaussienne,
binomiale et de Poisson). Le terme de trace (CIC) et p restent ceux de
`geepack::QIC()`. QIC = −2 (Q − CIC), QICu = −2 (Q − p).
`geese()` n'ajuste que ces quatre variances (« variance invalid » pour
inverse.gaussian, exécuté) ; une autre famille omettrait les deux
statistiques avec un avertissement. Le nombre de grappes et la plus
grande grappe comptent les lignes de poids positif de chaque série
(`.geeglm_cluster_sizes()`), 40 → 39.

`df = "clusters"` lit ce même compte (`.fit_cluster_count()`). Il prenait
`length(unique(fit$id))` : t(39) au lieu de t(38) sur ce cas (p de lwt
0,007255744 au lieu de 0,007332957, valeur du modèle ajusté sans ces
lignes), et sur des identifiants non triés un nombre de grappes qui
n'était pas celui du sandwich de geepack ni celui de la ligne du tableau
(39 au lieu de 173 séries). Trouvé par le rejeu croisé des lots.

Ce changement touche aussi les GEE pondérés sans poids nul et tous les
GEE Gamma : c'est voulu, la valeur d'amont y est fausse.

## Étalons

Fichier `tests/testthat/test-rows_zero_weights_counts.R` :

- balayage de 51 cas rangés en quatre cases (égal à 1e-8 ou à la
  tolérance de l'optimiseur ; le moteur compte ces lignes ; refusé en
  amont ; refusé par spicy). Toutes colonnes numériques du cadre et de
  la table longue, toutes statistiques du cadre, n et groupes, et les
  avertissements de spicy identiques des deux côtés ;
- RMSE égale à `sqrt(mean(e^2))` du réajustement ; BIC égal à
  −2 logLik + ddl log(177) pour glm, negbin, glmer, glmmTMB ; sans poids
  nul, `stats::BIC()` au bit près ;
- n et groupes de glmer, glmmTMB, multinom, logistf, geeglm ;
- R² ajusté d'ivreg égal à la formule sur 177 et au réajustement ;
- QIC sans poids égal à `geepack::QIC()` (gaussienne, binomiale,
  Poisson) ; à poids entiers égal à celui des lignes développées pour
  les trois familles ; Gamma égal à −2 (Σ(−y/μ − log μ) − CIC), loin de
  la valeur d'amont (384,1 contre 3401,9 sur birthwt sans poids).
  `MuMIn` n'est pas installé : non comparé.

## Classement des classes

- Égal : lm, glm (binomiale, Poisson, Gamma), negbin, brglmFit,
  logistf, rlm `wt.method = "case"`, lmrob, nls, betareg, ivreg (AER),
  lm_robust, iv_robust, feols, feglm, fepois, glmer (binomiale,
  Poisson), glmmTMB (gaussienne, Poisson, binomiale), geeglm
  independence (trois familles), clmm, polr, clm, multinom, zeroinfl et
  hurdle Poisson, hurdle binomiale négative, Glm de rms (binomiale,
  Poisson, Gamma).
- Le moteur compte ces lignes : lmer, gam, rlm `inv.var`, geeglm
  exchangeable, selection, zeroinfl binomiale négative. Pour ce dernier,
  le gradient de theta de `gradNegBin()` (pscl 1.5.9) somme son terme
  sur toutes les lignes sans les poids : à valeurs initiales égales, les
  estimations diffèrent de 1e-3.
- Refusé en amont : glmrob, tobit, coxph, survreg, cph, flexsurvreg,
  mmrm.
- Refusé par spicy : rq, ols, lrm (binaire et ordinal), plm (tout plm
  pondéré).
- Hors case, rapporté : mlogit. `mlogit()` normalise les poids par
  `weights / mean(weights)` sur toutes les lignes, nulles comprises, et
  compte ces lignes dans `nobs()` et la vraisemblance : coefficients
  égaux (3,5e-8 à tolérance serrée), erreurs types plus petites de 0,2 à
  0,4 %. Le cadre de mlogit n'est pas dans ce lot : un refus du même
  modèle que rq est proposé à l'intégration.
