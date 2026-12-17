# ADR 2026-12-17 — Poids nuls : R² de Nakagawa des modèles mixtes, mlogit refusé

**Statut** : décidé sous délégation le 17 décembre 2026 (lot `nakzw`),
à relire par Amal. Suite des deux points laissés par le lot « poids
nuls, effectifs » (`2026-12-17-lignes-poids-nuls-effectifs.md`).

## Contexte

Une ligne de poids a priori nul reste dans le cadre du modèle sans être
une observation. Le lot précédent omettait, avec un avertissement, le R²
de Nakagawa d'un glmer ou d'un glmmTMB non binomial à poids nuls, et
laissait mlogit hors case. Données des mesures : `MASS::birthwt`, poids
1 à 3, 12 lignes de poids nul dont toute la grappe 40 (177
observations) ; pour mlogit, `mlogit::Heating`, poids 1 à 3, 9 situations
de choix de poids nul sur 900.

## Décisions

### 1. Le R² de Nakagawa d'un modèle mixte à poids nuls

Ce qui court sur les lignes dans le calcul (lu, puis mesuré) :

- la variance de la partie fixe (`stats::var()` du prédicteur sans
  l'offset) et la moyenne de z W z' de la partie aléatoire, dans
  `.nakagawa_components_merMod()` et `.nakagawa_components_glmmTMB()` ;
  performance fait de même (insight 1.8.0,
  `.compute_variance_fixed()` : `var(beta %*% t(X))` sur toutes les
  lignes ; `.compute_variance_random()` : somme divisée par `n_obs()`) ;
- le modèle nul de la loi de Poisson : ajusté sur le cadre avec ses
  poids, il écarte déjà les lignes nulles (estimations égales à celles du
  nul sans ces lignes) ;
- la variance propre à la loi : la constante du lien pour la binomiale,
  le λ du modèle nul pour Poisson, sigma et l'ordonnée du nul pour les
  familles lues par performance. Rien n'y court sur les lignes hors de
  l'offset moyen, que la voie native n'emploie pas ;
- l'ICC : glmer binomial et Poisson et glmmTMB gaussien ne prennent que
  les composantes de variance et le modèle nul, égaux (vérifié par le
  test métamorphique, lignes d'effets aléatoires comprises).

Décidé :

- **Familles natives** (gaussienne, binomiale, Poisson) : les deux
  variances sont pondérées par `.nakagawa_row_weights()`, les essais de
  la binomiale multipliés par 0 ou 1 selon le poids. Exact, sans
  réajustement. glmer Poisson : 0,0997 / 0,374 → 0,0957 / 0,372, égal au
  réajustement à 1e-16.
- **Familles lues par performance** (binomiale négative 1 et 2, Gamma,
  lognormale, Poisson généralisée, Conway-Maxwell, Poisson tronquée, t,
  zéro-enflées) : le modèle est réajusté sur les lignes de poids positif
  de son cadre (`.nakagawa_refit_on_rows()`, même construction que le
  modèle nul : termes lus dans le cadre, poids, offset), et
  `.nakagawa_r2()` est appelé sur ce réajustement. Garde : les effets
  fixes du réajustement doivent égaler ceux du modèle (tolérance 1e-4) ;
  sinon, ou si le réajustement échoue, le R² est omis avec un
  avertissement `spicy_fallback` qui dit laquelle des deux causes.
- **glmer hors binomiale et Poisson** : la garde du réajustement décide.
  Mesuré à la relecture sur la fonction de déviance de lme4 2.1.0,
  évaluée aux mêmes paramètres avec et sans les lignes nulles :
  - binomiale et Poisson : différence 0, avec ou sans groupe vidé.
  - Gamma et inverse gaussienne : différence 0 quand les lignes nulles
    sont éparses (effets fixes égaux à 1e-9). Elle n'est plus nulle
    quand un groupe n'a plus aucune observation (−0,03 sur ces données,
    où toute la grappe 40 pèse 0) : lme4 garde l'effet de ce groupe, et
    les effets fixes s'écartent de 1,7e-3 et de 3,6e-3.
  - gaussienne à lien non identité : déviance infinie et logLik −Inf
    (`gaussian()$aic` prend `sum(log(wt))`), effets fixes écartés de 0,52.
  - binomiale négative (`glmer.nb()`, `negative.binomial(theta)`) :
    différence −14 avec des lignes éparses, effets fixes écartés de 0,15
    à 0,27. lme4 y compte les lignes nulles.

  Quand les effets fixes du réajustement ne sont pas ceux du modèle, le
  R² est omis avec la cause (« the estimates of the model change without
  them »). Sous poids nuls, la voie native ne sert que la binomiale et
  Poisson.
- `.nakagawa_r2_rows()` disparaît ; `.nakagawa_r2_shown(fit, pos)` porte
  les lignes de poids positif.

Options pesées pour les familles de performance :

1. Réajustement sur les lignes positives (retenu) : environ 100 lignes
   commentaires compris (145 pour tout le point 1),
   égal à D par construction pour toute famille, aucune réécriture
   d'insight. Coût : un ajustement de plus, seulement sous poids nuls et
   quand la table montre le R².
2. Recalculer la variance fixe et aléatoire sur les lignes positives et
   prendre la variance résiduelle d'insight : plus court en temps de
   calcul, mais il faudrait reproduire la sémantique d'insight (pentes
   aléatoires lues dans la matrice fixe, effets aléatoires au niveau de
   l'observation rangés dans la dispersion) et la suivre à chaque
   version. Écarté.
3. Garder l'omission (état du lot précédent) : rejeté, le R² est
   calculable.

lmer et lme : non touchés. Un lmer à poids nuls a une log-vraisemblance
de −Inf dans lme4 (le même terme `sum(log(wt))`), et ses composantes de
variance ne sont pas celles de l'ajustement sans ces lignes (écart type
de l'effet aléatoire 39,68 contre 36,32 sur `sleepstudy` avec 4 poids
nuls, mesuré à la relecture). Son R² reste celui de l'ajustement tel
qu'il est, sur toutes ses lignes (0,0542 contre 0,0386 sans ces lignes),
sans avertissement, comme le reste de sa table. `nlme::lme()` n'a pas de
poids a priori (ses `weights` sont une fonction de variance).

Suite décidée à la relecture : les ajustements de lme4 dont le tableau
ne peut pas égaler celui du modèle sans les lignes nulles (lmer, glmer
gaussien à lien, binomiale négative, Gamma ou inverse gaussienne à
groupe vidé) seront refusés avec leur cause dans le lot de suite, comme
rq, ols et lrm le sont déjà. D'ici là, n et le BIC d'un tel glmer restent
pris sur les lignes positives par le lot précédent.

Tweedie (glmmTMB) : non comparé, l'ajustement sans les lignes nulles ne
converge pas sur ces données (logLik NA). Bêta, bêta ordonnée,
bêta-binomiale : toujours NA, des deux côtés. Dispersion modélisée : NA
des deux côtés.

### 2. mlogit à poids nuls : refusé

Cause, lue dans la source de mlogit 2.0-0 (archive CRAN) :

- `R/mlogit.R`, lignes 410-412 : les poids d'une situation de choix sont
  le minimum de ses lignes, puis `weights <- weights / mean(weights)`
  sur toutes les situations, nulles comprises ;
- `R/lnl.mlogit.R`, ligne 14 : `lnl <- sum(opposite * weights *
  log(Pch))`, ligne 20 : gradient pondéré ;
- `R/lnl.mlogit.R`, lignes 26-27 : le hessien
  `- suml(mapply(function(x, y) crossprod(x * y, y), P, XmPX))` n'est
  **pas** pondéré, et `vcov()` vaut `solve(-fit$hessian)` (mesuré : écart
  0) avec ce hessien (`R/mlogit.R`, ligne 716).

Mesuré (Heating, 9 situations nulles) : coefficients égaux à 2,6e-8 ;
logLik −1001,14 contre −991,13, rapport exactement 900 / 891 ; nobs 4500
contre 4455 ; erreurs types plus petites de 0,37 % à 0,61 %, sans facteur
commun (le hessien non pondéré y compte les 9 situations à poids plein ;
`fit$hessian` égal au hessien non pondéré recalculé à la main à 6e-9
près, pour une échelle de 9e6).

Options pesées :

1. Refus à l'entrée (retenu) : 30 lignes, même forme que
   `.refuse_rq_zero_weights()` (classe `spicy_unsupported`, compte des
   situations nulles, cause, remède).
2. Corriger sans réajuster : la logLik, l'AIC et le BIC se corrigent d'un
   facteur exact (891 / 900), mais les erreurs types non : il faudrait
   recalculer le hessien pondéré sur les situations positives, donc
   réécrire `lnl.slogit()` et ses variantes (nested, heteroscedastic,
   mixed, probit), et la variance robuste par grappes qui part de
   `estfun()`. Écarté : taille et entretien sans rapport avec le cas.

Question distincte, mesurée, non corrigée : un mlogit pondéré **sans**
poids nul n'est pas celui des données répétées. Coefficients égaux
(2,1e-8) ; logLik −991,13 contre −1978,91, rapport exact Σw / N =
1,9966 ; erreurs types plus grandes d'un facteur 1,405 à 1,426 (√(Σw/N)
= 1,413 si le hessien était pondéré : la dispersion autour de 1,413 vient
du hessien non pondéré). La table d'un mlogit pondéré affiche
`weights_kind = "none"` et n = 891 situations. Ce n'est pas le défaut des
poids nuls : rapporté à Amal (poids de sondage normalisés par mlogit,
variance sans les poids), aucune modification.

## Étalons

Fichier `tests/testthat/test-rows_zero_weights_r2_mlogit.R` :

- glmer Poisson, glmmTMB gaussien à pente aléatoire, glmmTMB Poisson à
  offset : toutes les statistiques du cadre et toutes les colonnes des
  coefficients égales au réajustement (1e-5), R² compris, sans
  avertissement ; R² du glmer Poisson égal au calcul à la main sur les
  lignes positives (Nakagawa et al. 2017, éq. 5.8, λ du nul sans ces
  lignes) à 1e-8, valeur 0,0957 (performance sur D : 0,095726) ;
- glmmTMB nbinom2, Gamma à `poly()` et `log()`, nbinom2 à offset en
  argument : égal au réajustement à 1e-6 ; nbinom2 égal à
  `performance::r2_nakagawa()` sur D (0,096878 / 0,349656 ; sur Z il
  donnerait 0,100840 / 0,352510) ;
- glmer Gamma et gaussienne log : R² omis, avertissement
  `spicy_fallback` avec la cause ; rien sans demande du R² ;
- réajustement impossible (simulé) : R² omis avec cette cause ;
- mlogit : refus `spicy_unsupported` (cadre et table), compte de 9
  situations, remède ; logLik de mlogit = celle de D × 900 / 891 ; D lu
  sans refus.

Dans `test-rows_zero_weights_counts.R`, glmer Poisson, glmmTMB gaussien
et glmmTMB Poisson comparent désormais les deux R² sans avertissement.
`MuMIn` n'est pas installé : non comparé.
