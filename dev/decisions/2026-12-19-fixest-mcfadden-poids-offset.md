# ADR 2026-12-19 — Le R² de McFadden d'un ajustement fixest pondéré ou avec offset

**Statut** : décidé sous délégation le 19 décembre 2026, pendant l'audit
des poids (point 21 de la liste du 18.12), mesuré et codé le même jour,
à relire par Amal.

## Contexte

Le tableau d'un ajustement GLM de fixest affiche le R² de McFadden lu
dans `fixest::fitstat(fit, "pr2")`, soit `1 - ll / ll_null`. L'audit des
poids avait relevé une valeur négative pour un `fepois()` pondéré. La
mesure (`MASS::birthwt`, fixest 0.14.2, R 4.6.2) montre un défaut plus
large : `ll_null` n'est pas la log-vraisemblance du modèle à constante
seule dès que l'ajustement a des poids ou un offset.

| Ajustement | `pr2` de fixest | Le même `glm()` |
|---|---|---|
| `fepois()` avec offset | −0,084 | 0,031 |
| `fepois()` pondéré | −0,112 | 0,042 |
| `fepois()` pondéré avec offset | −0,221 | 0,039 |
| `feglm()` binomial avec offset | −0,034 | 0,027 |
| `feglm()` binomial, poids non entiers | 0,184 | 0,034 |
| `feglm()` binomial, poids entiers | 0,034 | 0,034 |
| `fenegbin()` avec offset | −0,065 | 0,020 |

Trois causes, mesurées sur `fit$ll_null` et lues dans
`fixest:::get_model_null()` pour la deuxième.

- L'offset n'entre pas dans le modèle nul : `ll_null` vaut −237,295 avec
  et sans offset.
- Pour un Poisson à lien log, les sommes du modèle nul sont pondérées
  mais pas son terme log-factoriel.
- Pour un binomial, la log-vraisemblance de l'ajustement suit celle de
  `glm()`, qui arrondit les poids non entiers, alors que le modèle nul
  prend les poids tels quels.

La 0.14.1 affiche ces valeurs. Rejoué sur `spicy-wt-v0141` : −0,08,
−0,11, 0,18, −0,03 et −0,07, là où le `glm()` du même modèle affiche
0,03.

## Décisions

1. Sans poids ni offset, la valeur reste celle de fixest. Elle est
   exacte, et un ajustement `lean = TRUE` la garde.
2. Avec des poids ou un offset, un ajustement de Poisson, binomial ou
   binomial négatif prend le modèle nul du chemin `glm()` du package
   (`compute_pseudo_r2_glm()`) : la constante seule, sur la réponse, les
   poids et l'offset de l'ajustement. Sans offset, la constante ajuste
   la moyenne pondérée, quel que soit le lien. Avec offset, elle est
   ajustée par `glm.fit()`. Le binomial prend la log-vraisemblance de
   Bernoulli sur ses poids, comme le chemin `glm()`. Le binomial négatif
   prend le modèle nul de `MASS::glm.nb()`, theta réestimé.
3. Un ajustement `lean = TRUE` avec poids ou offset n'a pas de valeur.
   Il ne garde ni ses valeurs ajustées ni ses poids, et la valeur de
   fixest est la fausse.
4. Les autres familles (gaussienne, Gamma, gaussienne inverse, quasi)
   gardent la valeur de fixest. Elle repose sur la log-vraisemblance de
   fixest, qui n'est pas celle que la ligne `log_lik` du tableau affiche
   (celle de `glm()`), et le chemin `glm()` n'affiche pas de McFadden
   pour ces familles. Point laissé à Amal.
5. `femlm()`, `fenegbin()` et `feNmlm()` appelés avec `weights` sont
   refusés (`spicy_unsupported`). fixest avertit à l'ajustement que
   `weights` n'est pas un argument de ces fonctions, ajuste le modèle
   sans les poids et garde les poids dans l'objet. Mesure : écart nul
   sur les coefficients avec l'ajustement sans poids, pour les quatre
   familles de `femlm()`, pour `fenegbin()` et pour `feNmlm()`. Le
   remède nomme la fonction qui ajuste le modèle pondéré : `fepois()`,
   `feglm()` binomial, `feols()`, ou `MASS::glm.nb()` avec les effets
   fixes en facteurs (écart mesuré avec `fenegbin()` sans poids :
   1e-11). La 0.14.1 échouait sur ces ajustements par une erreur R
   brute (« subscript out of bounds »).

## Mesures après correctif

Quatorze ajustements comparés au même `glm()` ou `glm.nb()` : écart de
3e-11 au plus (probit pondéré avec offset), nul ou de l'ordre de 1e-16
pour les autres. La valeur du chemin fixest égale celle du chemin
`glm()` du package pour le même modèle (binomial à poids non entiers
avec offset, Poisson pondéré avec offset, binomial négatif avec
offset).

## Pesée

Le correctif ajoute environ 75 lignes dans
`R/regression_frame_fixest.R` (deux fonctions) et un fichier de tests
de 330 lignes. La solution plus courte, ne corriger que le Poisson
pondéré relevé par l'audit, laissait une valeur négative affichée pour
tout modèle de comptage avec exposition, un usage courant de `fepois()`.

## Candidat amont

`fixest:::get_model_null()` : offset absent du modèle nul, terme
log-factoriel non pondéré, poids du binomial. Rien n'est posté.
