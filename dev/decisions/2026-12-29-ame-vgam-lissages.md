# ADR 2026-12-29 : AME d'un `vgam()` à termes `sm.os()` ou `sm.ps()`, nom de l'AME d'une base

**Statut** : conception déléguée. Complète l'ADR du 27.12 sur les AME d'un
`vglm()`, qui refusait les `vgam()` à termes lissés.

## Contexte

Un `vgam()` à termes `sm.os()` ou `sm.ps()` avait son tableau mais pas ses
AME. L'enveloppe de prédiction du 27.12 prédit ces ajustements comme
VGAM, avec les nœuds de l'ajustement. Restait à savoir si l'erreur type
d'une AME tirée de la covariance d'un ajustement pénalisé tient.

Par ailleurs l'AME d'un terme à plusieurs colonnes s'appelait `age` pour
`ns(age, 3)`, `poly(age, 2)` et `bs(age, df = 4)`, et `bs(age)` pour
`bs(age)`.

## Décision

- Les familles qui ont leurs AME en `vglm()` les ont aussi en `vgam()` à
  termes `sm.os()` ou `sm.ps()`. La variable lissée a la pente moyenne de
  sa courbe, sur une ligne à son nom, une seule fois.
- Erreur type par la méthode delta sur la covariance que VGAM rend pour
  l'ajustement pénalisé, celle de l'information plus la pénalité, comme
  pour `mgcv::gam()`. Les paramètres de lissage estimés sont tenus pour
  connus.
- Une variance robuste reste refusée pour ces ajustements : les scores
  d'un ajustement pénalisé ne s'annulent pas à l'estimation.
- Un `vgam()` à termes `s()` reste refusé. VGAM ne rend la covariance que
  de sa partie linéaire.
- Critère d'entrée : à X fixe, le rapport entre l'erreur type moyenne et
  l'écart type empirique de l'AME de la variable lissée est entre 0,9 et
  1,15. Une famille qui le manque reste refusée par son nom. Aucune ne le
  manque.
- L'AME d'un terme à plusieurs colonnes porte le nom de sa variable dans
  `tidy()` et dans la sortie longue, `bs(age)` compris. Elle s'affiche sur
  l'en-tête du bloc du terme. `keep` et `drop` la trouvent sous le nom de
  la variable et sous celui du terme. Le RMST et la différence de risque
  d'un modèle de survie suivent la même règle. Un terme à une colonne,
  `log(age)` ou `ns(age)`, garde son nom.

## Étalons

Rejoués le 29.12 par des calculs indépendants du lot
(`replay29d.R`, 400 lignes simulées) :

- Estimation contre les différences finies du `predict()` de VGAM :
  écart de 4e-9 pour `poissonff` avec `sm.os()`, de 2e-10 pour `propodds`
  avec `sm.ps()`, six chiffres égaux pour `multinomial`.
- Erreur type contre un delta fait à la main, jacobien par perturbation
  des coefficients de l'objet VGAM, entre deux `vcov()` de VGAM : écart
  relatif de 7e-5 et de 2e-4, cinq à six chiffres égaux pour
  `multinomial`.
- Nom et valeur de l'AME pour `lm`, `glm` et `gam` avec `bs(age)`,
  `bs(age, df = 4)`, `ns(age, 3)` et `poly(age, 2)` : `age`, égale aux
  différences finies à 1e-10.
- `coxph` et `survreg` avec `bs(age)` : RMST de -2,170288 et -2,130814,
  différence de risque de 0,008715 et 0,008515, les valeurs refaites à la
  main sur `survfit()` et sur la forme fermée du Weibull.

En 0.14.1 l'AME de `bs(age)` s'appelait `bs(age)` et s'affichait sur une
ligne à part sous le dernier bloc, et un `coxph` n'avait ni RMST ni
différence de risque pour `bs(age)`.

## Simulation à X fixe

Mes tirages : n = 400, x uniforme sur [-2, 2], vraie courbe sin(1,5 x),
soit une période sur l'étendue de x. 200 tirages `poissonff`, 600
`multinomial` en deux graines, 200 pour chaque jumeau mgcv sur le même
plan.

| Ajustement | Rapport, variable lissée | Biais en écarts types | Couverture |
|---|---|---|---|
| `vgam`, `poissonff`, `sm.os()` | 1,06 | 0,62 | 0,935 |
| `gam`, Poisson, `s(x, bs = "ps")`, REML | 1,05 | 0,41 | 0,950 |
| `gam`, Poisson, `s(x)` par défaut | 1,00 | 0,69 | 0,890 |
| `vgam`, `multinomial`, `sm.os()`, 200 tirages | 1,00 à 1,08 | jusqu'à 0,63 | 0,910 à 0,940 |
| `vgam`, `multinomial`, `sm.os()`, 400 tirages | 0,94 à 1,03 | jusqu'à 0,52 | 0,885 à 0,942 |

Les termes linéaires et les facteurs ont un rapport de 0,94 à 1,08 et une
couverture de 0,93 à 0,995. Une ligne fait exception à 200 tirages
(rapport de 0,88, couverture de 0,92) et revient à 1,02 et 0,945 à 400.

Trois des 400 tirages `multinomial` ont averti. L'avertissement vient de
l'ajustement de VGAM (« convergence not obtained in 10 outer
iterations »), aucun ne vient du tableau.

Rapporté par le lot, non rejoué : treize familles, 1000 tirages chacune,
rapport de 1,01 à 1,10 et couverture de 0,943 à 0,972.

Lecture : l'erreur type est juste, le critère tient. L'intervalle de
l'AME de la variable lissée couvre moins que son niveau quand la courbe
est sinueuse pour la taille de l'échantillon. C'est le biais du lissage,
du même ordre pour `mgcv::gam()` sur le même plan. Le `gam` est servi
depuis longtemps avec ce biais : le `vgam` l'est aux mêmes conditions,
et les deux pages d'aide le disent.

## Pesée

Le lot ôte un refus et ajoute 9 lignes nettes à `R/` pour les AME des
`vgam`, 5 pour la règle de nommage. En face, un fichier de tests de 239
lignes sur les bases et 77 lignes sur les `vgam`. L'entretien porte sur
l'emplacement `smart.prediction` de l'objet VGAM, gardé par les tests
contre `predict()`.

## Limites

- La couverture de l'AME d'une variable lissée, dite plus haut. Elle
  vaut pour `gam()` et `bam()` comme pour `vgam()`.
- Les modèles ordinaux à effets non parallèles n'ont pas été simulés.
  Ils passent par la même prédiction et le même delta.
- `inline()` n'atteint pas encore l'AME d'une base sous le nom de sa
  variable. Lot suivant.
- Un `gam()` ajusté dans une fonction sur des données locales a ses AME
  calculées sur le model frame, avec un avertissement, là où un `glm()`
  et un `vgam()` retrouvent leurs données. Lot suivant.

## Références

Marra, G., & Wood, S. N. (2012). Coverage properties of confidence
intervals for generalized additive model components. *Scandinavian
Journal of Statistics*, 39(1), 53-74.
https://doi.org/10.1111/j.1467-9469.2011.00760.x (métadonnées vérifiées
par le DOI, article cité pour son objet et non relu à la page).

Yee, T. W. (2015). *Vector Generalized Linear and Additive Models: With
an Implementation in R*. Springer.
