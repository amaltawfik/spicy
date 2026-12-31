# ADR 2026-12-29 : AME d'un `mlogit()`

**Statut** : conception déléguée, corrigée le 30.12 après une relecture
indépendante. Lève le refus des AME pour le logit multinomial de
`mlogit::mlogit()`. L'en-tête « All alternatives » est une décision
d'Amal du 29.12.

## Contexte

Le tableau d'un `mlogit()` donnait les coefficients et refusait la
colonne AME. marginaleffects ne calcule pas de pente pour cette classe,
dont les données ont une ligne par alternative de chaque situation de
choix.

## Décision

- spicy calcule ces AME lui-même, sur le plan de l'ajustement et la
  forme fermée des probabilités, P_j = exp(x_j b) / somme_k exp(x_k b).
- Une variable de l'individu (`income`) a un AME par alternative, sur la
  probabilité de cette alternative, comme dans un `multinom()`. Ses AME
  somment à zéro sur les alternatives.
- Une variable des alternatives (`price`) a son effet propre : celui du
  prix de j sur la probabilité de j. Les effets croisés ne sont pas
  affichés, et la note le dit.
- La moyenne se prend sur toutes les situations de choix de
  l'ajustement, avec ses poids. Une alternative absente d'une situation
  y compte pour une probabilité nulle et un effet nul : l'échantillon
  est traité comme équilibré. C'est la convention par défaut de Stata
  ([CM] margins). L'autre convention, la moyenne sur les seules
  situations qui offrent l'alternative, donne un autre chiffre
  (-0,00548 au lieu de -0,00446 dans l'étalon ci-dessous).
- Erreur type par la méthode delta, avec le jacobien exact
  dP_j/db = P_j (x_j - somme_k P_k x_k). Test z, comme les coefficients.
  La variance est celle du tableau, robuste comprise.
- Refus de la colonne, avec le motif : logit emboîté, hétéroscédastique,
  à coefficients aléatoires, probit et tout ajustement dont un
  coefficient est tenu (`constPar`). Leurs probabilités n'ont plus la
  forme fermée dont l'erreur type est dérivée.
- Le bloc des coefficients communs à toutes les alternatives prend
  l'en-tête « All alternatives » (« Toutes les alternatives »), à la
  place de « Alternative-invariant ».

Corrections du 30.12 :

- Avant le calcul, le tableau vérifie que les données sont celles de
  l'ajustement. Il comparait les probabilités recalculées à celles de
  l'ajustement. Un `mlogit()` arrêté sur `ftol` garde les probabilités
  d'un pas de plus que ses coefficients, et le contrôle le prenait pour
  un ajustement dont les données avaient changé. Il compare maintenant
  les termes relus dans les données à ceux du cadre du modèle. Il
  compare aussi le plan aux scores que l'ajustement garde, ce qui révèle
  un codage changé depuis l'ajustement. Le motif du refus dit lequel
  des deux diffère.
- Un terme qui lit les autres lignes, `price - mean(price)`, est évalué
  sur les lignes où `mlogit()` l'a évalué : celles que `alt.subset`
  écarte comptent, celles qui sont ajoutées pour une alternative
  absente ne comptent pas.
- Les valeurs d'un terme se comparaient à un millionième de l'étendue
  de sa colonne, ce qui cachait un changement des petites valeurs d'un
  prédicteur à longue queue. Chaque valeur se compare maintenant à
  elle-même. L'étendue reste la mesure pour une base (`ns()`, `poly()`),
  réévaluée depuis ce que l'ajustement a lu.
- Un coefficient aléatoire de loi « zbu » ou « zbt » n'ajoute aucun
  paramètre à l'ajustement. Ce logit mixte passait pour un logit
  multinomial et sortait avec le motif des données changées. Il est
  refusé comme logit à coefficients aléatoires.
- Le pas de la pente moyenne est celui des autres classes (fiche sur le
  pas de la pente). Le premier calcul avait son propre pas : `x + h/2`
  s'arrondissait pour un prédicteur de grande moyenne, la pente d'une
  date-heure en secondes était fausse de 0,7 % et l'effet valait 0 à une
  moyenne de 1e13. Une pente qu'aucun pas ne peut mesurer est refusée
  avec un avertissement.
- Un effet nul n'a pas d'erreur type. Une constante de l'individu
  augmentée de son écart-type ne bouge pas : le tableau donnait 0 avec
  une erreur type de 0, là où celui d'un `glm` laisse la cellule vide.
- Le bloc des coefficients communs porte le même nom dans toutes les
  sorties (`"long"`, `tidy()`, `"data.frame"`, `as_structured()`). Ses
  lignes portent le nom de leur coefficient dans la vue typée :
  `inline()` les atteint et `p_adjust` trouve leurs valeurs p brutes.
- Les noms s'affichent sans accents graves dans tous les blocs. Un
  tableau réduit aux colonnes AME ne garde plus les lignes vides des
  coefficients communs et des constantes.

## Étalons

Rejoués le 29.12 par un calcul indépendant du lot et de marginaleffects
(`replay29e1.R`) : probabilités écrites à la main depuis les données en
largeur, vérifiées sur la log-vraisemblance de l'ajustement, AME en
forme fermée, erreur type par un delta à jacobien numérique sur
`vcov()`.

- `Fishing`, `mode ~ price + catch | income` : douze AME égaux aux
  valeurs à la main, erreurs types à 3e-10. Somme des AME de `income`
  sur les alternatives : -1e-21.
- `mode ~ 0 | income` : quatre AME égaux à la main (2e-9) et à ceux du
  `multinom()` jumeau.
- `mode ~ price | income | catch` (un coefficient par alternative) et
  `mode ~ price + catch | 0` : douze et huit AME, erreurs types à 3e-10.
- Un facteur de l'individu, variance classique puis `CR1` par grappes :
  seize AME, erreurs types à 3e-10 du delta pris sur la matrice du
  tableau. Ajustement pondéré : moyenne par les poids.
- Ensembles de choix inégaux (`charter` retiré à 219 pêcheurs sur
  1182) : douze AME égaux aux valeurs à la main sous la convention
  retenue, erreurs types à 4e-10.
- Logit emboîté, hétéroscédastique, à coefficients aléatoires : refusés
  avec leur motif.

Pas de la pente, rejoué le 30.12 contre la dérivée analytique et son
erreur type à jacobien numérique (`lot36/mlogit/11_step.R`,
`11_final.txt`) : dix-sept cas, `log(x)` et `sqrt(x)` d'un prédicteur
log-normal jusqu'à un écart-type logarithmique de 3, une valeur de 1e-7
parmi des valeurs entre 0 et 1, des moyennes de 1e6, 1,7e9, 1e11, 1e13
et 1e15. Écart relatif d'au plus 2,2e-6 sur l'AME et 3,4e-6 sur
l'erreur type.

En 0.14.1 la colonne AME d'un `mlogit()` était refusée.

## Pesée

Taille : un fichier neuf de 645 lignes dans `R/` et un fichier de tests
de 1154 lignes, corrections du 30.12 comprises (107 lignes nettes dans
`R/` et 356 dans les tests). Le calcul ne passe pas par marginaleffects :
l'entretien propre à la classe est la lecture des données en long et du
plan de `mlogit`. La règle qui dit quand une pente existe est celle de
toutes les classes (fiche sur le pas de la pente).

## Limites

- Les effets croisés ne sont pas affichés.
- Un facteur d'un `mlogit()` n'a pas de ligne de référence dans le tableau,
  avec ou sans AME.
- Un modèle sans variable de l'individu ni constante, `y ~ 0 | 0 | x`,
  n'affiche pas la ligne « Reference alternative ».
- Sous `reflevel`, `fit$model$probabilities` de mlogit n'est pas dans
  l'ordre des alternatives (à signaler à l'auteur). spicy lit
  `fit$probabilities`, qui l'est.
- Un `mlogit()` emboîté, mixte ou probit porte le titre d'un logit
  multinomial.
- Un codage changé depuis l'ajustement peut échapper au contrôle quand
  le facteur n'entre que par une interaction avec une variable à valeur
  extrême.

## Références

- StataCorp (2025), *Stata Choice Models Reference Manual*, Release 19,
  entrée « margins » : « The default treats the sample as if it were
  balanced with alternatives not in a choice set considered as
  alternatives with zero probability of being chosen. »
