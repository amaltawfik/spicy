# Terme calculé sur les données dans la formule, nom non syntaxique

Date : 2026-12-29 (lot 31).

## La question

Centrer ou réduire un prédicteur dans la formule est un geste courant :
`y ~ I(age - mean(age)) + sex`. Pour calculer un AME, les données sont
déplacées puis repassées dans la formule, et `mean(age)` y est
recalculée sur les données déplacées. R ne fige à l'ajustement que
`poly()`, `ns()`, `bs()` et `scale()`. Que doit montrer le tableau pour
les autres termes ?

## Décision

Jamais un nombre faux. Quand la valeur du terme se fige proprement, les
constantes lues à l'ajustement (la moyenne, l'écart type) sont écrites
dans les `predvars` du modèle, et l'AME est celui du modèle ajusté sur
la colonne calculée d'avance. La prédiction ainsi figée est vérifiée
sur une moitié des lignes avant d'être utilisée. Une seule détection
sert l'AME et les colonnes RMST et différence de risque.

Quand la valeur d'une ligne dépend des autres lignes (`rank(x)`,
`ave(x, g)`), les cellules restent vides, et l'avertissement nomme le
terme et donne le remède : calculer la colonne dans les données avant
d'ajuster. Avec `cut(x, 3)` ou `x > median(x)`, seul l'AME de `x` est
vide, parce que la prédiction saute à un seuil. Celui des autres
prédicteurs est juste.

Un prédicteur au nom non syntaxique (`` `my age` ``) a son AME sur la
ligne de son coefficient.

## Pesée

Le correctif ajoute environ 700 lignes à `R/`, dont un fichier neuf
(`R/by_row_terms.R`, 362 lignes), et trois fichiers de tests. Refuser
tout terme de ce genre aurait été plus court, mais le centrage dans la
formule s'enseigne dans tous les cours de régression. Laisser faire est
ce que faisait la 0.14.1 : un AME divisé par deux, sans message.

## Mesuré

- `lm`, `y ~ I(age - mean(age)) + sex`, 500 lignes : la 0.14.1 donnait
  0,0224 pour `age`. La valeur juste est le coefficient, 0,0448.
- Logit, même terme : 0,0068 en 0.14.1 contre 0,0136, la moyenne de
  p(1 - p) fois le coefficient. `log(age / mean(age))` : 0,0226 contre
  0,0432.
- `polr`, `lmer`, `glmer`, `glm.nb` : mêmes AME que le modèle ajusté sur
  la colonne centrée d'avance, à 1e-14 près. En 0.14.1, la moitié.
- `scale()`, `poly()`, `ns()`, `bs()` et `I(scale(age)^2)` : justes avant
  comme après, contre une dérivée numérique de `predict()`.
- `cut(age, 3)` et `age > median(age)` : l'AME de `sex` égale la valeur
  calculée à la main. La 0.14.1 ajoutait une ligne `age` à 0.
- `rank(age)` : la 0.14.1 affichait 0,598 pour une quantité qui n'est
  pas un effet de l'âge.
- Cox : RMST et différence de risque égaux à ceux du modèle sur la
  colonne centrée d'avance, erreurs types bootstrap comprises sous la
  même graine.
- Noms non syntaxiques, sept modèles : mêmes lignes et mêmes valeurs
  qu'avec des noms simples. En 0.14.1, la colonne AME d'un `lm`, d'un
  `glm` ou d'un `glm.nb` échouait, et les autres modèles mettaient
  l'AME sur des lignes à part.

## Limites laissées

- Avec `rank()` ou `ave()`, toute la colonne AME est vide, y compris
  pour les prédicteurs dont l'AME est défini.
- Un modèle `feols()`, `ols()` ou `plm()` qui porte un tel terme n'a pas
  d'AME, avec le motif : ces classes réévaluent leurs termes.
- `lme`, `gls`, `gam`, `rlm`, `ols` et `plm` refusent un nom non
  syntaxique dès l'ajustement.
