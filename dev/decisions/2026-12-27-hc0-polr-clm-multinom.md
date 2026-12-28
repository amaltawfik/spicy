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

## Suite du 2026-12-28 (lot 28e)

- Une seule fonction, `.cumulative_estfun()`, forme les scores de tout
  `polr()` et de tout `clm()` : seuils `flexible`, `symmetric`,
  `symmetric2`, `equidistant` (par le jacobien `tJac` de l'ajustement),
  liens logit, probit, cloglog, loglog et cauchit, poids, offset, termes
  `scale` et `nominal`. Elle remplace les deux fonctions du lot 28d et
  l'appel à `sandwich::estfun()`, qui s'arrêtait sur les seuils
  structurés et le lien loglog et laissait l'offset hors des scores. La
  0.14.1 refusait ces ajustements sous `"CR1"`.
- `mclogit::mblogit()` prend `"HC0"` et `"CR1"` sur ses propres scores,
  (y - n p) x par ligne de données. Une ligne de comptages compte pour
  une observation.
- Les liens Aranda-Ordaz et log-gamma d'un `clm()` estiment un paramètre
  de plus : seule la variance classique leur est ouverte, et le refus le
  dit. Restent refusés au calcul un offset dans `scale` et
  `sign.location = "positive"`.
- Le message d'échec ne nomme plus `sandwich::estfun()` quand les scores
  sont ceux de spicy, et un `bootcov()` pondéré reçoit l'avertissement.

Étalons, par exécution : la log-vraisemblance par ligne écrite à la
main, égale à `logLik()`, dérivée par `numDeriv::jacobian()`, et la
forme D M D avec D = `vcov()`. Écart à l'erreur type du tableau : 1e-11
au plus sur douze `clm()` (quatre seuils, cinq liens, poids, offset), sur
un `polr()` loglog et sur un `mblogit()` avec et sans poids. Le jumeau
`multinom()` d'un `mblogit()` est à 2e-6. Sur les ajustements que
sandwich sait traiter (logit, probit, cloglog, sans poids ni offset), le
tableau reste égal à `sandwich::vcovCL()` et à `sandwich::sandwich()` à
1e-16.

Un `clm()` cauchit s'écarte de sandwich de 1e-6 : ordinal borne les
seuils extrêmes à plus ou moins 1e5, et la loi de Cauchy y laisse 3,2e-6
de probabilité, alors que les scores de spicy prennent l'infini. Le
contrôle des probabilités ajustées tolère donc 1e-5.

Pesée : 70 lignes nettes dans `R/` pour le lot, dont 27 pour les scores
(une fonction en remplace deux). Ne plus dépendre de sandwich pour ces
classes retire aussi le contournement de l'offset, qui devait tomber à
la correction amont.

## Suite du 2026-12-28 (lot 28g)

Trois cas de `clm()` laissés par le lot 28e entrent dans la fonction de
scores, et `mblogit()` se combine sur données imputées.

- Offset dans `scale` : calculé sous `"HC0"` et `"CR1"`. La 0.14.1 le
  refusait.
- `sign.location = "positive"` : calculé. Défaut publié : la 0.14.1
  rendait sous `"CR1"` des erreurs types fausses, sans message (0,108
  pour 0,070 sur mon exemple). `sign.nominal = "negative"` : calculé, et
  les lignes non proportionnelles ont le signe que dit leur note.
- Lien cauchit : les scores prennent les bornes ±1e5 qu'ordinal donne à
  ses seuils extrêmes. L'écart avec `sandwich::sandwich()` passe de
  1e-6 à 8e-12, et le contrôle des probabilités revient à 1e-6.
- `mblogit()` sur un `mira` : estimations, variances robustes et AME
  combinées par les règles de Rubin. `df.residual()` d'un `mblogit`
  compte autrement que celui d'un `multinom` : les degrés de liberté se
  donnent en nombre par `df`, et l'aide le dit.
- Les messages d'AME d'un `rms::Glm()` nomment `Glm`, où ils disaient
  « this `glm` fit ».

Rejoué par moi. Pour les trois `clm` (signe positif, offset dans
`scale`, `sign.nominal = "negative"`) : log-vraisemblance écrite à la
main égale à `logLik()`, scores par dérivée numérique, sandwich D M D
avec D = `vcov()`. Erreurs types de la table à 9e-12 au plus de ce
calcul sous HC0 et CR1. `mblogit` sur cinq imputations : erreurs types
égales à celles des règles de Rubin écrites à la main (3e-17), jumeau
`multinom` à 1e-6.

Pesée : 32 lignes nettes dans `R/`.

Restes : la note « Offset: » ne nomme pas l'offset du `scale` d'un
`clm`. `MASS::polr()` au lien cauchit borne sa vraisemblance à ±100, et
son `logLik()` s'écarte de celui de ses probabilités ajustées : l'AIC
affiché est celui de MASS. Brouillons amont écrits, non postés : poids
de `robcov()` et de `bootcov()`, dispersion d'un `Glm` sous `robcov()`,
bornes cauchit d'ordinal, signe positif dans sandwich, cauchit de MASS.
