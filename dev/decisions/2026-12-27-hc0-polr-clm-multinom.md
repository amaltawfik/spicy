# ADR 2026-12-27 : `vcov = "HC0"` pour `polr()`, `clm()` et `multinom()`

**Statut** : HC0 validé par Amal le 27.12, HC0 seul. Réalisation déléguée.

## Contexte

Les trois classes n'avaient que la variance par grappes (`"CR1"`). Tous
les `"HC"` étaient refusés, et le motif donné pour `multinom` (pas de
résidus de travail ni de leviers) était inexact : les scores existent,
seul le levier manque.

## Décision

- HC0 = D M D. D est `vcov(fit)`, l'inverse de l'information observée. M
  est la somme des produits croisés des scores, un par ligne. Poids et
  offset sont comptés. Aucun facteur de petit échantillon.
- Les scores sont ceux de sandwich pour un ajustement simple. spicy forme
  les siens pour un offset, pour un `multinom` pondéré et, c'est nouveau,
  pour un `clm` avec `scale` ou `nominal` (`.clm_parts_estfun()`).
- Ce dernier calcul ouvre aussi `"CR1"` aux `clm` avec `scale` ou
  `nominal`, refusés jusque-là faute de scores. Décidé sous délégation :
  même calcul et même étalon que HC0, et le refus aurait laissé ces
  ajustements avec HC0 sans CR1.
- Refusés avec les mots du `vglm` : `"HC1"` (facteur n / (n - k) défini
  pour un modèle à une équation), `"HC2"` à `"HC5"`, `"CR2"`, `"CR3"`
  (levier non défini pour plusieurs prédicteurs linéaires), `"CR1S"`.
- Restent refusés : un `clm` à seuils autres que `"flexible"`, à offset
  dans `scale`, à lien loglog ou Aranda-Ordaz, ou à poids nuls ; un
  `multinom` sur une matrice d'effectifs ou ajusté avec `contrasts`.

## Étalons

- Lot, pire écart relatif des erreurs types contre un calcul à la main :
  7,5e-7 (`polr` : logit, probit, cloglog, avec poids, offset ou les
  deux), 5,8e-8 (`clm`, mêmes cas), 3,3e-8 (`multinom` à trois modalités,
  simple et pondéré), 7,3e-7 (36 `clm` avec `nominal`, `scale` ou les
  deux). `sandwich::sandwich()` sans poids ni offset : 5e-16. CR0 à une
  grappe par ligne : 1e-15.
- Rejeu indépendant (log-vraisemblance écrite à la main et vérifiée
  contre `logLik()`, dérivée par numDeriv, D = `vcov(fit)`) : HC0 et CR1
  à 1e-10 près pour un `polr` pondéré avec offset, un `clm` pondéré avec
  `nominal` et `scale`, un `clm` probit avec offset et un `multinom`
  pondéré. Intervalles et valeurs p cohérents avec ces erreurs types.

## Restes rms du même lot

- Un `ols()`, un `lrm()` ou un `cph()` pondéré passé par `robcov()` porte
  une variance qui laisse les poids de côté (rms 8.3.0). Les chiffres
  affichés restent ceux de l'ajustement, un avertissement le dit et
  renvoie à `vcov = "CR0"` avec `cluster`. Vérifié sur un `lrm` : 0,064
  par `robcov()`, 0,142 par `"CR0"`, valeur du `glm` jumeau à 1e-5 près.
- Pas d'avertissement pour un `Glm()` : `robcov()` y compte les poids.
- Le refus d'un `"CR"` autre que CR0 nomme l'estimateur, plus le package.

## Pesée

14 lignes nettes de `R/` pour HC0 et les scores du `clm`, 29 pour
l'avertissement rms, hors aide. Un fichier de tests neuf pour HC0.

## Limites

- `"CR0"` reste refusé pour les trois classes alors qu'un `vglm` l'offre.
- Quand les scores sont ceux de spicy, le message d'échec nomme encore
  `sandwich::estfun()`.
- L'avertissement rms ne couvre pas un `bootcov()` pondéré (non mesuré).
