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
