# ADR 2026-12-29 : lignes d'un facteur selon son codage

**Statut** : règle décidée sous délégation le 28.12. Exception du codage à
somme nulle validée par Amal le 29.12.

## Contexte

Les lignes d'un facteur se lisent dans l'ajustement depuis les lots du
17.12. Sous le codage par défaut, chaque coefficient compare une modalité à
la référence, et le tableau le met sur la ligne de cette modalité.

Sous un autre codage, le tableau gardait cette disposition alors que les
coefficients ne mesurent plus la même chose. Mesuré le 28.12 sur un facteur
aux modalités 0, 1 et 2 sous `contr.sum`, colonnes B et AME : la ligne « 1 »
portait B = -0,03, la première colonne du codage, et AME = 1,30, la modalité
1 contre la modalité 0. Deux quantités sans rapport sur une même ligne. Un
avertissement le disait, le tableau non, et c'est le tableau qui part dans
un article.

Autres défauts du même ordre : sous `contr.treatment(3, base = 2)`, la
ligne de référence nommait la première modalité au lieu de celle du codage,
et sous `contr.SAS` le coefficient se lisait contre la dernière modalité et
l'AME contre la première, avec deux cellules « (ref.) » sur deux lignes.

## Décision

- Une ligne de coefficient prend le nom d'une modalité seulement quand le
  codage mesure cette modalité contre une modalité de référence. Sinon
  c'est une ligne de contraste, qui garde le nom du coefficient et ne
  partage jamais sa ligne avec l'AME d'une modalité.
- Codage indicateur à autre référence (`contr.SAS`,
  `contr.treatment(base = )`, `relevel()`) : la référence affichée est
  celle du codage. L'AME, la différence de RMST et la différence de risque
  se comparent à cette même référence.
- Codage à somme nulle (`contr.sum`) : exception voulue. Chaque coefficient
  est l'écart d'une modalité à la moyenne des modalités, il a donc une
  modalité à nommer. Ses lignes portent le nom de la modalité, et une note
  dit que chaque coefficient compare sa modalité à la moyenne des modalités
  (à leur moyenne géométrique quand les coefficients sont exponentiés) et
  nomme la modalité qui n'a pas de coefficient.
- Tout autre codage (Helmert, polynomial, matrice de l'utilisateur) : les
  lignes de contraste viennent d'abord, puis le bloc des AME d'un seul
  tenant, sa référence en tête. Une note dit que chaque coefficient est un
  contraste du codage posé sur le facteur, et nomme ce codage quand
  l'ajustement en garde le nom.
- Les notes disent « chaque coefficient » et non « chaque ligne » : quand
  une colonne AME est affichée, la ligne porte aussi un AME, qui ne suit
  pas le codage.
- Un codage se reconnaît à sa valeur, pas à son nom : `contr.sum` donné en
  fonction, en nom ou en matrice se traite de la même façon.
- L'avertissement qui signalait le mélange disparaît avec lui.

## Étalons

Rejoués le 29.12 par `replay31b.R`, sur l'arbre du lot puis sur l'arbre
réuni. Vingt et une classes, six codages par classe (indicateur à autre
base, SAS, somme nulle, Helmert, polynomial, matrice de l'utilisateur) :

- les lignes B sont les coefficients de l'ajustement, écart nul ;
- les AME du facteur sont ceux du même modèle ajusté en codage indicateur
  avec la même référence. Écart relatif sur l'estimation : 7e-15 au plus
  pour les classes à solution unique calculée d'un coup (`lm`, `glm`,
  `gls`, `lme`, `gam`, `survreg`, `lm_robust`), 7e-6 pour `polr`, 6e-5 pour
  `glmer`, 4e-4 pour `zeroinfl`. Le reste vient de la tolérance de deux
  optimisations. Pour `rq()`, 0,03 : sa solution n'est pas unique et change
  avec le codage.

Une relecture indépendante a trouvé six défauts, que j'ai reproduits et que
le lot a corrigés. Le plus grave arrêtait le tableau de tout `brmsfit` avec
AME. Le rejeu a été refait sur l'arbre réuni, avec les mêmes écarts.

## Pesée

Taille : 910 lignes nettes dans `R/` (22 fichiers touchés, 1 522 ajoutées
et 612 retirées) et 1 515 dans les tests. C'est la plus grosse part du lot
de fin décembre : la règle vaut pour toutes les classes, et chacune garde
ses contrastes à sa façon.

L'autre voie était d'avertir, comme avant, et de laisser le tableau tel
quel. L'avertissement ne part pas avec le tableau dans un article.

## Limites

- La modalité sans coefficient d'un codage à somme nulle n'a pas de ligne
  calculée. Proposé à Amal, non codé.
- Le codage polynomial d'un facteur ordonné n'a pas de phrase de note
  propre. Proposé aussi.

## Références

Fox et Weisberg (2019, 3e éd.), sections 4.7.2 et 4.7.3, citations relevées
le 29.12 dans le texte du livre. Le PDF de la bibliothèque est un livre
numérique sans folio imprimé : les pages viennent des liens de son index.

- Somme nulle, p. 226 : « Each coefficient compares the corresponding level
  of the factor to the average of all the levels. » Juste avant : « the
  coefficient for the last level [...] is implicitly constrained equal to
  the negative of the sum of the coefficients for the other levels, and the
  redundant last coefficient is omitted from the model. »
- Helmert, p. 225-226 : « Each of the Helmert regressors compares one level
  beyond the first to the average of the preceding levels. »
- Polynomial, p. 228 : « The coefficients for type.ord represent linear and
  quadratic trends across the levels of the factor. »
- Page 226, `car::contr.Sum()` met le nom de la modalité dans le nom du
  coefficient (`[S.bc]`, `[S.wc]`) : nommer par la modalité les lignes d'un
  codage à somme nulle a ce précédent.
