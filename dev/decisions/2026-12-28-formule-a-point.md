# Formule à point (`y ~ .`) d'un ajustement lme4 ou plm

2026-12-28, lot 28f.

## Le défaut

lme4 et plm gardent la formule telle qu'elle est tapée. `terms()`,
`predict()` et les réajustements échouent sur le `.` ou le relisent sur
d'autres données, où il peut prendre les poids ou le facteur de groupe
pour un prédicteur. En 0.14.1 la colonne AME d'un `lmer()` ou d'un
`glmer()` à point était vide (vérifié). Dans ce cycle, le test du rapport
de vraisemblance de la note d'un tel `lmer()` donnait un χ̄² de 0,00 et
p = 1.000, nombre faux jamais publié.

## Décision

Une fonction, `.fit_without_dot()`, réécrit la formule de la copie de
l'ajustement avec ses termes en toutes lettres, à l'entrée du tableau.
Tout ce qui lit ensuite la formule (AME, coefficients standardisés, test
de la note, lignes et en-têtes) lit la même.

## Pesée

43 lignes nettes dans `R/` pour lme4 et plm ensemble, au-dessus du seuil
de 30 lignes par point donné aux lots. L'autre voie était de refuser le
`.` avec un message qui demande d'écrire les termes. La réécriture est
gardée : le modèle est juste, l'utilisateur n'a rien fait de faux et un
seul point d'appel sert quatre lectures de la formule. La fonction touche
aux attributs du cadre de modèle d'un `merMod` (`predvars.fixed`), ce qui
dépend de lme4. Les tests comparent donc le tableau entier à celui du
jumeau écrit en toutes lettres : un changement de lme4 les ferait
échouer.

## Mesuré

Rejoué par moi sur d'autres données que celles des tests : `lmer()` et
`glmer()` avec `y ~ . - id + (1 | id)`, pente aléatoire, `vcov = "CR2"`,
et `plm()` en pooling, within et random. Mêmes lignes dans le même ordre
que le jumeau, écart de 0 sur les estimations, les erreurs types, les
bornes et les valeurs p, tableau imprimé identique ligne à ligne.

## Limites, laissées

- Un `lmer()` pondéré à point : lme4 prend les poids pour un prédicteur
  (coefficient `(weights)`). C'est un autre modèle que celui qu'on croit
  ajuster. Le tableau montre ce que lme4 a ajusté et les coefficients
  standardisés restent absents, avec un avertissement qui en donne la
  raison.
- `y ~ . + (1 | id)` sans retirer le facteur de groupe : lme4 l'ajoute
  aux prédicteurs (44 coefficients dans mon essai). Même traitement.
- `log(y) ~ .` : lme4 met la réponse parmi ses propres prédicteurs.
- Un `plm()` dont la formule est en deux parties (`y ~ x | z`) n'est pas
  réécrit.

## Dans le même lot, affichage

Les interactions des effets d'échelle et des effets non proportionnels
d'un `clm()` s'écrivent avec « × » et prennent `labels`, comme un terme
`poly()` des effets non proportionnels. À plat, `labels` atteint les
interactions d'un `multinom()` placé à côté d'un autre modèle. La 0.14.1
écrivait « gb:w » et « u: x:gb » sans libellé (vérifié). La note des
seuils d'un `vglm` dit quand ses constantes sont des points de coupure de
signe opposé.

Deux points instruits sans code passent au lot suivant : le R² de
Nakagawa affiché pour un `glmmTMB` sans effet aléatoire, et l'ordre des
lignes d'un `multinom` à côté d'un `glm`.
