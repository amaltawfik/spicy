# ADR 2026-12-29 : effets marginaux moyens d'un modèle de sélection

**Statut** : décidé sous délégation le 29.12, corrigé le 30.12 après une
relecture indépendante.

## Contexte

`sampleSelection::selection()` et `heckit()` ajustent le modèle de sélection
de Heckman. Un probit dit si le résultat est observé, une régression décrit
le résultat sur les lignes observées, et les erreurs des deux équations sont
corrélées. Le tableau donnait les coefficients des deux équations et
refusait la colonne AME. marginaleffects ne lit pas la classe `selection`.

Un prédicteur présent dans les deux équations agit deux fois, sur la chance
d'être observé et sur le résultat. Un AME de ce modèle n'a de sens que si le
tableau dit sur quelle quantité il porte.

## Décision

- Lignes de l'équation de sélection : AME sur la probabilité d'être
  observé.
- Lignes de l'équation de résultat : AME sur l'espérance du résultat dans
  toute la population, observé ou non. Pour un résultat binaire, sur la
  probabilité du résultat dans toute la population. C'est la quantité que
  le modèle estime en corrigeant la sélection. L'espérance du résultat chez
  les seuls sélectionnés ajoute le terme du ratio de Mills inverse, qui
  mêle les deux équations : elle n'est pas affichée.
- Une variable présente dans les deux équations a deux AME, chacun sur sa
  ligne. Une note dit sur quoi porte chacun.
- Chaque AME ne dépend que des coefficients de son équation. Le calcul
  passe par une vue de l'équation et par le bloc correspondant de la
  variance de l'ajustement, erreurs types par la méthode delta.
- Moyenne : la sélection sur toutes les lignes de l'ajustement, le résultat
  sur toutes les lignes dont les régresseurs du résultat sont connus,
  sélectionnées ou non.
- Les ajustements en deux étapes sont servis comme ceux du maximum de
  vraisemblance. La covariance entre les deux équations, que la méthode en
  deux étapes ne donne pas, n'entre dans aucun de ces AME.
- Refusés avec leur motif : `treatReg()`, qui est un modèle à effet de
  traitement. Un résultat observé par intervalles a son tableau et pas
  d'AME.
- Une variance que l'ajustement donne infinie (information singulière) vide
  l'erreur type, l'intervalle et le test des coefficients et des AME, avec un
  avertissement qui nomme les coefficients. Le tableau n'imprime pas « Inf ».
- Un coefficient tenu par `fixed` n'a ni erreur type ni test. Un AME n'en
  perd que si aucun coefficient estimé n'y entre.
- sampleSelection n'applique pas un `offset()` : le tableau le dit par un
  avertissement, avec la façon de l'entrer (un prédicteur dont le
  coefficient est tenu à 1).
- Les facteurs sont lus avec le codage en vigueur à l'ajustement.
- Dans un tableau à plusieurs modèles, les avertissements des AME nomment le
  modèle et l'équation.
- `heckit(..., inst = )` est refusé pour le tableau entier. Les erreurs
  types de l'ajustement sont calculées sur les régresseurs et non sur leur
  projection sur les instruments. Elles sont trop petites, et le tableau
  les afficherait sans pouvoir les corriger.

## Étalons

Rejoués le 29.12 sur l'arbre du lot (`replay29e2.R`), données `Mroz87` :
sélection sur l'âge, son carré, le revenu, les enfants et l'éducation,
résultat sur l'expérience, son carré, l'éducation, la ville et une
interaction.

- Maximum de vraisemblance, sept AME contre un calcul à la main (dérivée de
  la prédiction de chaque équation, méthode delta sur le bloc de la
  variance) : estimations égales aux huit décimales lues, erreurs types à
  6,6e-4 près en relatif. Âge sur la sélection : -0,00775892 (0,0026244)
  pour (0,0026247) à la main. Éducation sur le résultat : 0,44424654
  (0,0756950) pour (0,0756889).
- La moyenne du résultat porte sur les 753 lignes. Sur les 428 lignes
  observées, l'éducation donnerait 0,45680 et l'expérience 0,02649 pour
  0,02517.
- Deux étapes : mêmes écarts, 2,6e-3 au plus sur une erreur type
  (éducation sur le résultat, 0,1026650 pour 0,1029312). Les AME de la
  sélection sont ceux du probit seul passé par le tableau : -0,007786559
  (0,002625824) pour -0,00778658 (0,0026322). `heckit()` et
  `selection(method = "2step")` donnent les mêmes nombres.
- `subset =` : sept AME égaux au calcul à la main, erreurs types à 4,8e-4.
- Valeurs manquantes : moyenne sur les lignes de l'ajustement. Poids : la
  moyenne pondérée est confirmée (0,0329167654 pour 0,0329167655 à la
  main).
- Résultat binaire : six AME égaux à `mean(dnorm(eta)) * b`, erreurs types
  à 1,5e-3 près. Refus de `treatReg()` : message lu.

Relecture du 30.12 : dix constats, dont huit reproduits sur l'arbre du
lot avant correction. Vingt-quatre des vingt-cinq blocs de tests ajoutés
échouent sur cet arbre. Le vingt-cinquième, `log()` avec des zéros, y
passait déjà : les valeurs étaient justes contre le calcul à la main. Sur la
0.14.1, une variance infinie s'imprimait « Inf » avec p = 1,000, un
coefficient tenu s'imprimait avec une erreur type de 0,00 et p < 0,001, et
l'offset ignoré n'était pas signalé.

`heckit()` avec `inst =`, rejoué sur la 0.14.1 (`heckit_inst.R`), erreur
type du coefficient de l'éducation dans l'équation de résultat :

| Calcul | Erreur type |
|---|---|
| l'ajustement (ce que la 0.14.1 affichait) | 0,1066 |
| σ²(X'X)⁻¹ sur les régresseurs, à la main | 0,0992 |
| doubles moindres carrés à la main, sans correction de la première étape | 0,2931 |
| bootstrap des deux étapes, 600 tirages | 0,4501 |

La cause est lue dans la source de sampleSelection 1.2.16 :
`heckit2fit()` passe `model.matrix(outcomeMod)`, les régresseurs d'origine,
à `heckitVcov()` (lignes 165 à 172).

## Pesée

Taille : 335 lignes nettes dans `R/`, dont un fichier neuf de 256, et 602
dans les tests. Les corrections du 30.12 ajoutent 332 lignes dans `R/`
(seize fichiers) et 942 dans les tests. Le calcul lui-même est celui de toutes les classes : la vue
d'une équation est un modèle linéaire généralisé, et le seul entretien propre
à la classe est la relecture des lignes que `selection()` a gardées.

Le refus de `inst =` retire un tableau que la 0.14.1 affichait. Il passe en
changement cassant dans NEWS. L'autre voie, recalculer la variance dans
spicy, reviendrait à refaire l'estimateur d'un autre package pour un
argument rare.

## Limites

- Avec `start =`, les données de l'appel sont relues et comparées à ce que
  la vraisemblance de l'ajustement garde : la réponse, les poids et les
  régresseurs. L'aide dit ce qui échappe à ce contrôle.
- Une fonction de contrastes de l'utilisateur changée depuis l'ajustement
  fait refuser les AME, et le motif accuse alors les données.
- Une formule écrite hors de la fonction où sont les données, avec
  `start =` : les données ne sont pas retrouvées, les cellules restent
  vides avec leur avertissement.
- L'effet d'un prédicteur sur le résultat des seuls sélectionnés n'est pas
  proposé.
- Vérifié avec sampleSelection 1.2.16 seulement.

## Références

Citations relevées le 29.12 dans le texte des sources.

- Heckman (1979, p. 154) pose la distinction : « The population regression
  function for equation (1a) may be written as E(Y1i | X1i) = X1iβ1 », et
  pour l'échantillon sélectionné « E(Y1i | X1i, sample selection rule) =
  X1iβ1 + E(U1i | sample selection rule) ». Page 156, ce second terme est
  le ratio de Mills inverse.
- Wooldridge (2018, 2e éd. française, p. 714-715) : « L'équation d'intérêt
  est (17.46) », le modèle sur toute la population, et « E(y|z,s = 1) =
  xβ + ρλ(zγ) [...] Souvenez-vous que nous voulons estimer β. »
- StataCorp (2025), [R] heckman postestimation. La prédiction par défaut de
  `predict` et de `margins` est `xb` (p. 2 à 4). Page 5 : « The default
  statistic produced by predict after heckman is the expected value of the
  dependent variable from the underlying distribution of the regression
  model. In the wage model of [R] heckman, this is the expected wage rate
  among all women, regardless of whether they were observed to participate
  in the labor force ». `psel` est « the probability of selection (or being
  observed) » (p. 3). `ycond` et `yexpected` existent à côté, et `margins`
  les refuse après un ajustement en deux étapes (p. 4).
- StataCorp (2025), [R] heckman, p. 9 : « the coefficients on age and
  education level represent the estimated marginal effects of the
  regressors in the underlying regression equation. »

Le choix de spicy est donc le défaut de Stata. Dans le manuel de Stata,
`y*` désigne le résultat mis à 0 quand il n'est pas observé (`yexpected`),
et non la variable latente : la fiche et les notes n'emploient pas cette
notation.

Non lus : Greene (2018, p. 950-957) et Cameron et Trivedi (2022,
p. 974-981), que [R] heckman cite pour l'effet marginal conditionnel. Ils
ne sont pas dans la bibliothèque.
