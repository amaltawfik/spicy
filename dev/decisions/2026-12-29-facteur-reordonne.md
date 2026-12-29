# Facteur mis dans un autre ordre, après l'ajustement ou dans la formule

Date : 2026-12-29 (lot 30).

## La question

Un utilisateur ajuste un modèle, puis change l'ordre des niveaux d'un
facteur de ses données, souvent pour le modèle suivant
(`d$g <- relevel(d$g, "b")`). Le tableau du premier modèle doit-il
suivre les données ou l'ajustement ? Et où vont les AME d'un facteur
réordonné dans la formule (`relevel(g, "b")`) ?

## Décision

Le tableau est celui de l'ajustement. À l'entrée de
`table_regression()`, les niveaux de chaque facteur sont lus dans
l'ajustement. Quand leur ordre a bougé dans les données de l'appel et
que les deux ensembles de niveaux sont emboîtés, les données sont
remises sur les niveaux de l'ajustement avant tout calcul. Un niveau
renommé ne se rattrape pas : les AME restent vides, avec un message.

Un facteur réordonné dans la formule garde ses AME sur les lignes du
terme, contre la référence du terme.

Un `gls()` ou un `lme()` ajusté sans `data` retrouve ses variables dans
l'espace de travail. Elles sont vérifiées contre l'ajustement et
refusées dès que l'une a changé.

## Pesée

Le correctif ajoute 261 lignes à `R/` et un fichier de tests de 713
lignes. Deux autres voies ont été écartées. Refuser tout tableau dont
un facteur a bougé est plus court, mais pénalise un geste courant.
Suivre les données est ce que faisait la 0.14.1 : les coefficients
restent ceux de l'ajustement, et les AME, les lignes de référence et
les colonnes RMST prenaient une autre référence sans le dire.

## Mesuré

- Vingt-huit classes, le même script avant et après un `relevel()` des
  données : les AME sont identiques. En 0.14.1, pour un `lm`, les lignes
  `gb` 0,99 et `gc` -0,38 devenaient `ga` 0,38 et `gb` 1,37.
- `glm` binomial avec `relevel(g, "b")` dans la formule : -0,2887 et
  -0,4793, comme le même modèle ajusté sur des données réordonnées
  d'avance.
- `relevel(factor(g), "b")` : la 0.14.1 donnait 0,2848 sous l'étiquette
  `b` et -0,1892 pour `c`. Les valeurs justes sont -0,2848 pour `a` et
  -0,4740 pour `c`.
- `gls` et `lme` sans `data` : mêmes AME qu'avec `data`. La 0.14.1
  laissait les cellules vides.
- Sur 100 000 lignes, aucun ralentissement net du tableau d'un `lm` ou
  d'un `glm` (mesure bruitée par d'autres processus).

## Limites laissées

- `fct_rev(g)` dans la formule d'un `lme`, `plm`, `vglm`, `logistf` ou
  `mblogit` : les AME restent sous `g`, contre la référence des données.
- Un terme qui recode (`fct_collapse()`, `interaction()`,
  `factor(labels = )`) garde un bloc `g` à part : les contrastes sont
  ceux de la variable des données.
- Une variable présente dans deux termes n'est pas déplacée.
- Un `gls` dont les données ont changé perd sa ligne de référence,
  alors que `fit$contrasts` porte ses niveaux.
- Un facteur ordonné à l'ajustement d'un modèle fixest puis réordonné :
  AME vides, avec un message.

## Suite du 29.12 : les limites levées

- `fct_rev(g)`, `fct_infreq(g)`, `relevel(factor(g), "b")` et
  `factor(g, levels = )` dans la formule d'un `lme`, `plm`, `vglm`,
  `logistf` ou `mblogit` : les AME sont sur les lignes du terme, contre
  sa référence. Vérifié contre le même modèle ajusté sur la colonne
  réordonnée d'avance et contre les prédictions de ce jumeau, écart nul.
  `predict()` de ces classes réévalue le terme sur les nouvelles données
  sans les niveaux de l'ajustement.
- `C(g, contr.sum)`, `C(g, base = 2)` et `C(g, contr.treatment)` dans la
  formule : l'AME de `g` est donné pour `lm` (aussi en CR2), `glm`,
  `gam`, `glmmTMB`, `mmrm` et `lmer`, et pour `gls` et `lme` avec
  `base = 2`, seule forme que nlme accepte. Écart au jumeau de 2e-8 au
  plus. La 0.14.1 donnait deux lignes `g` sans modalité pour `lm` et
  `glm`, et une colonne vide pour `gam` et `glmmTMB`.
- Un `gls` ou un `lme` dont les données ont changé ou disparu garde la
  ligne de référence de ses facteurs, lue dans l'ajustement. Une
  variable caractère n'en a pas, car l'ajustement ne garde pas ses
  niveaux. Un modèle fixest n'en garde aucun, et un avertissement le
  dit.
- `polr` avec un offset et `relevel(factor(g), "b")` : AME égaux au
  calcul à la main, à 1e-16. Quand l'offset dépend de `x`, l'AME de `x`
  compte ce que l'offset ajoute.
- `feols(lean = TRUE)` sur des données nommées `d` : l'AME est calculé.
  fixest cherchait les données dans son espace de noms, où `d` est une
  fonction. Un ajustement `lean` dont les données ont perdu des lignes
  n'a plus d'AME, avec un avertissement. La 0.14.1 moyennait sur les
  lignes restantes (0,0927 au lieu de 0,0928).
- Un `lm` ou un `glm` ajusté avec `model = FALSE` dont les données ont
  changé est refusé. La 0.14.1 donnait 0,0927, puis 0,0852 après un `x`
  doublé, pour une valeur juste de 0,0928.

## Limites laissées après cette suite

- Sous `C(g, base = 2)`, ou un codage posé sur la variable avec une
  autre référence, le coefficient est contre cette référence et l'AME
  contre la première modalité. Traité avec l'affichage par codage.
- Un `gam` à `C()` ajusté dans une fonction n'a pas d'AME : mgcv ne
  garde pas l'environnement, et le message le dit.
- `predict()` de fixest ne tient pas compte des contrastes posés sur une
  variable : l'AME est vide, avec la raison.
- Un terme qui recode garde son bloc `g` à part, sans ligne de
  référence.
