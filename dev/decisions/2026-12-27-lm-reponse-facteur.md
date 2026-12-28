# `lm()` dont la réponse est un facteur (lots 25c et 25d)

## Statut

Décidé le 2026-12-27 sous délégation, à rapporter à Amal. Changement d'un
comportement publié (0.14.1).

## Contexte

`lm(f ~ x)` avec `f` en facteur n'échoue pas : R avertit et ajuste sur les
codes entiers des niveaux, sans résidus. Le tableau de la 0.14.1 montrait
une colonne de coefficients seule, sans erreur type, test ni R². Sur
données imputées le lot 25c gardait ces coefficients, pour rester égal au
tableau d'un seul jeu.

## Décision

`table_regression()` refuse un `lm()` dont la réponse est un facteur, seul
comme sur données imputées (classe `spicy_unsupported`) :

> The response of this `lm` model is a factor.
> `lm()` fitted it on the integer codes of its levels: no standard error,
> test, or R-squared is defined.
> For a factor with two levels, fit `glm(family = binomial)`. For more
> levels, fit `MASS::polr()` or `nnet::multinom()`.

Une réponse logique ou codée 0/1 reste acceptée : c'est le modèle de
probabilité linéaire. `lm_robust()` et `iv_robust()` lisent un facteur
dont les étiquettes sont des nombres (« 0 », « 1 ») et donnent alors un
tableau juste, gardé. Avec d'autres étiquettes ils n'estiment aucun
coefficient, et ce cas est refusé avec sa propre raison.

## Pourquoi un refus

Un tableau de coefficients sans erreur type ressemble à un résultat et
n'en est pas un. Avant la 1.0 le package préfère une erreur qui dit quoi
ajuster à la place.

## Vérifié par exécution

- Refus pour un facteur à deux niveaux, à trois niveaux, ordonné, dans une
  liste de modèles et pour un `mira`. Une réponse logique et une réponse
  numérique donnent leur tableau.
- `lm_robust()` avec les étiquettes « 0 » et « 1 » : égal au modèle de la
  variable numérique 0/1, écart 0.
- `feols`, `ivreg`, `rlm`, `plm`, `lme`, `gam`, `tobit`, `svyglm` : R
  échoue à l'ajustement, rien à refuser.
- Rejeu du lot : 89 fichiers en un processus, 31 160 attentes, 0 échec.

## Pesée

25 lignes nettes dans `R/`. Le retour anticipé du R² écrit par le lot 25c
est retiré, devenu inatteignable.

## Limites

`rms::ols()`, `nlme::gls()`, `quantreg::rq()` et `robustbase::lmrob()`
ajustent un facteur à deux niveaux sur les codes 1 et 2 et rendent des
erreurs types : le tableau est fidèle à l'ajustement, avec une constante
décalée de 1. Décision : un avertissement, pas un refus (lot 25e).

## Suite du 2026-12-28 (lot 25e)

Les classes qui ajustent un facteur sur ses codes et rendent des erreurs
types reçoivent un avertissement de classe `spicy_caveat`, une fois par
modèle, dans `table_regression()` comme dans
`table_regression_outcomes()` :

> The response of this `ols` model is a factor.
> The model was fitted on the integer codes of its levels: the
> coefficients are in units of those codes.
> For a factor with two levels, fit a linear model of a 0/1 variable or
> `glm(family = binomial)`. For more levels, fit `MASS::polr()` or
> `nnet::multinom()`.

### Pourquoi un avertissement et pas un refus

Le refus de `lm()` tient à ce que l'objet n'a ni erreur type ni test.
Ici l'ajustement est complet et le tableau lui est fidèle : pour deux
niveaux les pentes sont celles du modèle de la variable 0/1 et seule la
constante est décalée de 1. Refuser retirerait un tableau juste. Pour
trois niveaux ou plus le modèle traite les codes comme une échelle
d'intervalle, ce que l'utilisateur doit savoir et peut vouloir.

### Classes, mesurées par exécution

- `ols`, `gls`, `rq`, `lmrob`, `mmrm` : codes 1, 2, etc. Avertis.
- `glmmTMB` gaussien : codes 0, 1, etc. Averti à partir de trois niveaux.
  À deux niveaux c'est le modèle de la variable 0/1, sans avertissement.
- `glmmTMB` binomial, bêta-binomial ou ordinal : la famille lit le
  facteur, sans avertissement.
- `glm`, `Glm`, `glmrob`, `rlm`, `feols`, `feglm`, `lmer`, `lme`, `plm`,
  `geeglm`, `gam`, `nls`, `ivreg`, `svyglm`, `vglm`, `betareg`, `tobit`,
  `stan_glm` : R échoue à l'ajustement, rien à dire.

Rejoué par moi : pour chaque classe avertie et un facteur à deux niveaux,
à trois niveaux et ordonné, un seul avertissement et des coefficients et
erreurs types égaux à ceux du modèle ajusté sur les codes (écart 0, 5e-9
au plus pour `lmrob`). En 0.14.1 les tableaux de `ols`, `gls` et
`glmmTMB` sortaient sans message.

### Deux corrections voisines

- Un `mira` de `lm()` à réponse facteur dont l'ordre des niveaux change
  d'un jeu à l'autre recevait le message sur l'ordre. Il reçoit le refus
  du facteur.
- Un `gls()` à réponse logique recevait à tort « The data of Model 1
  cannot be found ». Défaut de ce cycle, jamais publié : la 0.14.1 donne
  le tableau sans message (vérifié).

### Pesée

25 lignes nettes dans `R/`, un seul point d'appel dans
`as_regression_frame_validated()`.

### Restes, pour le lot suivant

- `rq` à réponse facteur : un avertissement anonyme de `summary.rq()`
  (« '-' not meaningful for factors ») reste à côté du nôtre, et la ligne
  AIC manque.
- `ols` à réponse facteur avec les AME : un avertissement anonyme (« no
  non-missing arguments to max ») vient de la vérification des
  prédictions. Les AME sont justes.
- `gls` à réponse facteur : le message « data cannot be found » sort à
  côté du nôtre. `gls()` ne garde pas de résidus d'un facteur et les
  lignes ne se vérifient pas par la réponse.
- `ols` dont les données ont disparu : l'objet ne dit pas que la réponse
  était un facteur, pas d'avertissement.
