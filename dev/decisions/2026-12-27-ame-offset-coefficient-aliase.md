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

## Suite du 2026-12-28 (lot 26e)

Les quatre restes du lot 26d sont traités.

### AME d'une date, d'une date-heure, d'un `difftime`

marginaleffects ne calcule aucune pente pour ces classes et fait échouer
toutes les AME du modèle. La 0.14.1 laissait la colonne vide avec le
message brut de marginaleffects, et sous `"CR2"` perdait la ligne sans
message (vérifié sur son arbre).

Méthode : le même ajustement lu sur le nombre de la variable (jours pour
une date, secondes pour une date-heure, unité propre d'un `difftime`),
passé à marginaleffects par `set_modeldata()`. Il n'est retenu que si ses
prédictions sont celles de l'ajustement. L'aide dit l'unité. Un `lm()`
passe par les contrastes du package et ne dépend pas de marginaleffects.

Rejoué par moi : `lm()` en classique, HC3 et CR2, `glm()` binomial en
classique, HC3 et CR1. Estimations, erreurs types et degrés de liberté
égaux à ceux du modèle ajusté sur `as.numeric()`, écart 0. Pour le
`glm()`, l'AME écrite à la main (moyenne de β p (1 − p)) redonne la
table.

`set_modeldata()` date de marginaleffects 1.0.0 et le plancher déclaré
est 0.29.0. Sous une version plus ancienne, et quand le modèle ne prédit
pas pareil sur le nombre (`cut(date, "year")` dans la formule), la
colonne reste vide avec la raison et la marche à suivre :

> marginaleffects computes no slope for `when`, of class `Date`. Put it
> in the data as a number (`as.numeric()`) or as a factor, and refit the
> model.

Le plancher n'est pas relevé : rien n'y oblige, et ce serait une
décision d'Amal.

Non retenu : un repli qui garde les AME des autres prédicteurs quand la
date ne se lit pas comme un nombre. Il coûte environ 40 lignes et touche
les deux enveloppes qui taisent les avertissements de marginaleffects
pour toutes les classes. Le réajustement que le message demande donne la
table complète, AME de la variable découpée comprises, là où le repli
n'en donnerait qu'une partie.

### Nom et ordre des lignes d'AME

- L'AME de `x` dans `y ~ I(x - k)` est sur la ligne de son coefficient,
  `I(x - k)`, sous toute variance. La constante `k` ne compte plus comme
  une variable du terme.
- Les variables sans coefficient propre (`a` et `b` dans
  `y ~ b:g + a:g`) suivaient l'ordre alphabétique de marginaleffects en
  classique et en HC3, et l'ordre de la formule sous CR2. Elles suivent
  l'ordre de la formule partout. Changement visible par rapport à la
  0.14.1, dit dans NEWS.

### glmmTMB à coefficient aliasé

- La table ne répète plus le message « dropping columns from
  rank-deficient conditional model » que glmmTMB émet à chaque matrice
  qu'il reconstruit (deux fois par table en 0.14.1, jusqu'à quatre sur
  la branche). Le message de l'ajustement et l'avertissement de la table
  restent.
- `.glmmTMB_sandwich()` appelle d'abord `glmmTMB::sandwich()` et ne forme
  le produit que si cet appel échoue. La version de développement de
  glmmTMB corrige l'échec. Elle n'a pas été exécutée ici : son
  installation dans une bibliothèque privée a été refusée par le contrôle
  des permissions de la session. Son code a été lu (la matrice rendue ne
  porte que les paramètres estimés), et un faux `sandwich()` de cette
  forme redonne notre matrice. Non vérifié : un ajustement à paramètres
  fixés par `map`.

### Pesée

83 lignes nettes dans `R/`, dont 48 pour les dates (seuil de 30 dépassé :
18 lignes pour le message qui nomme la variable, demandé à la relecture).

### Restes

- Le repli décrit plus haut, non retenu.
- À surveiller : la version de développement de glmmTMB change `vcov()`
  quand la matrice contient des NA (lu dans son NEWS).
- Candidat amont, brouillon écrit et non posté : `predict(newdata = ,
  re.form = NA)` de glmmTMB rend NA quand l'offset porte une constante
  absente de `newdata`.
