# AME avec un offset ou un coefficient aliasé (lot 26c)

## Statut

Décidé le 2026-12-27 sous délégation, à rapporter à Amal. Code dans
`R/regression_ame.R`, tests dans `tests/testthat/test-ame_offset_aliased.R`.

## Contexte

Six défauts relevés par le lot 26b, tous reproduits par exécution sur la
branche et sur la 0.14.1.

| Cas | 0.14.1 |
|---|---|
| Prédicteur aliasé d'un `svyglm()`, `lmer()`, `glmer()` | AME de 0, sans erreur type |
| `survreg()`, `tobit()`, `glmmTMB()` avec une colonne aliasée | toutes les AME vides |
| `rms::Glm(offset = )` | AME fausses |
| `multinom()` avec `offset()` | AME vides, raison de marginaleffects |
| `glmmTMB()` ou fixest, offset hors des données | AME vides, texte de marginaleffects |
| `gam()` ou `bam()` avec `offset = ` et un lien non identité | AME fausses |

## Décision

1. Coefficient aliasé : les cellules d'AME du prédicteur aliasé sont
   vides, comme celles de son coefficient, et les autres prédicteurs
   gardent les leurs. Les coefficients absents se lisent dans l'ajustement
   (`fixef(add.dropped = TRUE)`, `fixef()$cond`, `fit$coefficients`).
2. `gam()` et `bam()` avec `offset = ` : l'AME est calculée. `predict()` de
   mgcv ignore cet argument sur des données, pas un terme `offset()`.
   L'ajustement passé à marginaleffects porte donc son offset comme terme
   de sa formule et colonne de ses données, lu dans le cadre du modèle. Le
   lot 26b laissait ces AME vides avec un avertissement : le calcul
   remplace ce repli. Sous le lien identité l'offset ne compte pas dans une
   pente et rien ne change.
3. `rms::Glm(offset = )` : AME vides avec un avertissement. `Glm()` évalue
   l'argument puis ajuste sans lui (rms 8.3-0) : ses coefficients sont
   ceux du `glm()` sans offset. Calculer une AME reviendrait à choisir
   entre le modèle demandé et le modèle ajusté.
4. `multinom()` avec un offset : refus avant tout appel à `predict()`, qui
   ne compte pas l'offset et lit au-delà de sa matrice (nnet 7.3-20,
   résultats différents d'un appel à l'autre et un arrêt de R observé).
5. `glmmTMB()` et fixest dont l'offset n'est pas une colonne des données :
   AME vides, l'avertissement dit comment réajuster. Une constante de la
   formule (`offset(k * lo)`) n'est pas un tel vecteur.

## Étalons

Ceux du lot : le modèle jumeau sans la colonne aliasée, ou avec `offset()`
dans la formule. Écarts mesurés : 0 sur l'estimation, 5e-6 au plus sur
l'erreur type, 1,9e-6 contre le `glm()` pour un `gam()` sans lissage.

Mon rejeu sur la branche d'intégration, indépendant du lot :

- `svyglm`, `lmer`, `glmer`, `survreg`, `glmmTMB` avec et sans effet
  aléatoire : AME égales à celles du jumeau, écart 0 sur l'estimation,
  9e-8 au plus sur l'erreur type.
- `gam(y ~ x + s(z) + g, family = poisson, offset = lo)` : AME calculées à
  la main (moyenne de la dérivée de exp(Xb + offset), différences finies
  pour le lissage, contraste des niveaux pour le facteur, erreur type par
  la méthode delta sur `vcov(fit)`). Estimations égales à 7 chiffres,
  erreurs types à 1e-6. Sans l'offset dans la prédiction, l'AME de `x`
  vaudrait 0,70 pour 1,19.
- `bam()` et `gam()` gaussien : égaux au jumeau `offset()`.
- `Glm(offset = lo)` : coefficients égaux à ceux du `glm()` sans offset.

## Pesée

154 lignes nettes dans `R/`, dont 60 pour le `gam()`. L'autre option pour
le `gam()` était de garder les cellules vides (0 ligne) : un modèle de
comptage avec exposition est un usage courant de mgcv, et l'utilisateur
n'a pas à réécrire son appel pour obtenir une AME.

## Limites

- `glmmTMB()` avec effets aléatoires et une constante dans l'offset : AME
  marginales vides, texte de marginaleffects (lot 26d).
- La note d'un `Glm(offset = lo)` dit encore « Offset: lo. » (lot 28e).
- `lm()` sous `"CR2"` : une variable présente seulement dans une
  interaction perd ses lignes d'AME sans avertissement (lot 26d).
- `glmmTMB()` à colonne aliasée sous `vcov = "CR0"` : refusé, car
  `glmmTMB::sandwich()` échoue (lot 26d).
- Candidats amont, non signalés : `Glm()` ignore `offset = ` (rms),
  `predict()` d'un `multinom()` à offset (nnet).

## Suite du 2026-12-28 (lot 26d)

Trois des limites ci-dessus sont levées.

- `lm()` sous `"CR2"` ou `"CR3"` : les variables présentes seulement dans
  une interaction, les prédicteurs logiques et les prédicteurs caractères
  ont leurs lignes d'AME. La 0.14.1 les perdait sans message (`y ~ x + x:g`
  ne gardait que `x`, `y ~ x:g` aucune ligne). Étalon : le contraste écrit
  à la main, sa variance par `clubSandwich::vcovCR()`, ses degrés de
  liberté par `clubSandwich::Wald_test(test = "HTZ")`. Écart 0 sur
  l'estimation et l'erreur type, 7e-15 sur les degrés de liberté, pour
  cinq formules sous les deux variances.
- `glmmTMB()` avec effets aléatoires et une constante dans l'offset
  (`offset(k * lo)`) : les AME sont calculées. `predict()` sans les effets
  aléatoires met à NA tout nom de la formule absent des données, donc la
  constante est ajoutée aux données de la prédiction et tenue hors des
  prédicteurs. Étalon : le jumeau `offset(lo2)`, écart 0, et le calcul à
  la main aux effets aléatoires nuls.
- `glmmTMB()` à coefficient aliasé sous `"CR0"` et `"CR1"` : la variance
  est calculée. `glmmTMB::sandwich()` s'arrête sur un tel ajustement
  (1.1.15.2), donc le produit pain, viande, pain est formé sur les
  paramètres estimés, avec `vcov(full = TRUE)` et `glmmTMB::meatHC()`, et
  le coefficient absent garde le NA de `vcov()`. Étalon : le même modèle
  sans la colonne, écart 0 sur les coefficients, les AME et la matrice
  (Poisson, binomiale négative, `dispformula`, partie zéro, sans effet
  aléatoire, test de Wald de `nested = TRUE`).

Pesée : 43 lignes nettes dans `R/`, dont 16 pour le sandwich. Le refus
aurait coûté moins, mais la variance du modèle sans la colonne est celle
que l'utilisateur attend, et elle s'obtient sans rien réécrire de
glmmTMB.

Laissé : `Glm(offset = rep(0, n))` reste sans AME. On n'y arrive qu'avec
un offset constant, et l'offset écrit dans la formule donne l'AME.

Restes pour le lot suivant : un prédicteur `Date` ou `difftime` d'un
`lm()`, le nom de la ligne d'AME d'un glmmTMB sous `"CR0"` pour
`I(x - k)`, l'ordre des lignes d'AME de `y ~ x:g + x:lg` entre `"HC3"`
et `"CR2"`, le message de glmmTMB répété à chaque prédiction d'un
ajustement à colonne aliasée.
