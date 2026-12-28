# Colonnes RMST et différence de risque de `cph()`, `flexsurvreg()` et `svycoxph()`

2026-12-28, lot 29C.

## La question

Trois classes du registre n'avaient ni AME ni colonne d'effet absolu :
`rms::cph()`, `flexsurv::flexsurvreg()` (et `flexsurvspline()`) et
`survey::svycoxph()`. L'instruction du lot 29 a regardé pour chacune si
une AME avait un sens et avec quel étalon.

## Décision

Pas d'AME pour ces classes. La moyenne d'une différence de prédicteur
linéaire ou de risque relatif d'un modèle de Cox n'est pas un effet
absolu. Le temps de survie moyen d'un modèle paramétrique extrapole
au-delà du suivi et peut être infini. Le refus de l'AME le dit et renvoie
aux colonnes `"rmst"` et `"risk_diff"`, déjà servies pour `coxph()` et
`survreg()`, qui donnent l'effet absolu par g-computation sur un horizon
choisi.

- `cph()` : le `coxph()` de son propre appel, tenu aux coefficients du
  `cph` sans itération, passe par le moteur de `coxph()`. Sa
  log-vraisemblance est comparée à celle de l'ajustement avant tout
  calcul.
- `flexsurvreg()` et `flexsurvspline()` : courbes standardisées de la loi
  ajustée, erreurs types par bootstrap des lignes.
- `svycoxph()` : estimation avec les poids du plan, variance par
  réplication du plan. Un plan à linéarisation est répliqué par jackknife
  (un réajustement par unité primaire), un plan déjà répliqué garde ses
  poids de réplication.

## Pesée

154, 297 et 195 lignes nettes dans `R/`. `flexsurv::standsurv()` ne sert
pas de moteur : il ne prend pas les poids. Il reste un étalon des tests.

Pour `svycoxph()`, aucune référence publiée ne donne la variance d'un
contraste de survie standardisée sous un plan complexe. La méthode
n'entrait donc que si une simulation de couverture passait. Le jackknife
passe. Le bootstrap de sous-échantillons, prévu comme repli pour les
plans à beaucoup d'unités primaires, ne passe pas (couverture de 0,922 et
0,923 pour la covariable continue, sur 1000 tirages) : il n'est pas
livré. Au-delà de `boot_n` unités primaires le tableau est refusé, et le
message dit de monter `boot_n` ou d'ajuster le modèle sur un plan
répliqué.

## Mesuré

Simulation du lot, jackknife, six contrastes par plan, 1000 tirages :

| Plan | Couverture à 95 % | Erreur type moyenne / écart type empirique |
|---|---|---|
| 30 grappes de 15 | 0,951 à 0,961 | 1,012 à 1,027 |
| 5 strates de 8 grappes, poids inégaux | 0,934 à 0,950 | 0,993 à 1,033 |
| poids seuls, 300 unités | 0,936 à 0,956 | 0,989 à 1,039 |

La première lecture du troisième plan portait sur 420 tirages et montrait
une cellule à 0,929. Le total a alors été fixé à 1000 pour les trois
plans et la porte lue sur ce total.

Rejoué à part sur `survival::lung`, avec des calculs écrits à la main :

- `cph()` : colonnes égales à celles du `coxph()` jumeau (3e-14, modèle
  additif, `strat()`, poids) et à la g-computation à la main (40,06 jours
  et −0,187 pour le sexe). Avec l'`eps` par défaut de `cph()`, l'écart au
  `coxph()` est de 2e-4 jour ;
- `flexsurvreg()` : égal à `survreg()` (2e-8 en relatif, Weibull et
  log-logistique) et à l'intégrale à la main de la loi de Weibull
  ajustée. Le spline est égal aux courbes de `summary()` moyennées ;
- `svycoxph()` : estimation égale à la g-computation pondérée à la main,
  erreur type égale au jackknife à la main, une grappe retirée à la fois
  (14,123 jours et 0,0654).

## Refus

- `cph()` : variance de `robcov()`, de `bootcov()` ou de `cluster()` (le
  bootstrap des lignes ne la suivrait pas), plusieurs `strat()`, données
  début-fin.
- `flexsurvreg()` : risque de fond (`bhazard`), troncature à droite, loi
  définie par l'utilisateur, données début-fin, appel impossible à
  réajuster.
- `svycoxph()` : plan calé ou post-stratifié sans réplication, deux
  phases, probabilités inégales données par `pps`, unité primaire seule
  dans sa strate, plus d'unités primaires que `boot_n`.

## Limites laissées

- Un `cph()` s'arrête à `eps = 1e-4` par défaut, avant `coxph()`. Les
  colonnes sont celles de ses coefficients, l'aide le dit.
- Le jackknife d'un plan sans grappes réajuste le modèle une fois par
  répondant. `boot_n` borne ce coût.

## Suite du même jour

Quatre points repris après l'entrée du lot.

`rms::strat()` écrit avec son préfixe. rms 8.3.0 cherche le terme par le
nom `strat` et laisse tomber le terme préfixé sans le dire. Sur `lung`,
`cph(~ age + rms::strat(sex))` a la log-vraisemblance et le coefficient
de `cph(~ age)` (-742,3175 et 0,01897), alors que `strat(sex)` donne
ceux de `coxph(~ age + strata(sex))` (-636,8774 et 0,01648). Le modèle
n'est donc pas stratifié et le refus des colonnes était fondé. Seul son
message, qui parlait des données, était faux. Le tableau avertit
maintenant que le terme est resté hors de l'ajustement, et le refus des
colonnes donne cette raison.

`cph()` à terme `cluster()`. `vcov()` rend la variance de Lin et Wei,
celle de `coxph(cluster = )`, et garde la variance du modèle dans
`naive.var`. La note la nomme. Sous `vcov = "CR0"`, la 0.14.1
bâtissait un second sandwich sur le premier : 0,2113 pour `sex` là où
l'ajustement et `coxph` donnent 0,1733 (38 grappes). Le tableau garde
maintenant l'erreur type de l'ajustement. La comparaison de
`nested = TRUE` devient un test de Wald sur cette variance (8,51 à
1 ddl, recalculé à la main), comme pour `coxph`. La 0.14.1 montrait un
rapport de vraisemblance (9,55) sous des erreurs types robustes. Un
`robcov()` appliqué à un tel ajustement fait lui-même le double
sandwich : le tableau montre cette variance telle quelle, avec un
avertissement.

Lignes de référence. Chaque colonne d'estimand crée sa ligne de
référence, comme l'AME. Un facteur ordonné ou sous `contr.sum()` n'en
avait pas, et la case des autres facteurs restait vide.

Plan de sondage sans degré de liberté résiduel. Un `svyglm` ou un
`svrepcoxph` qui a autant de coefficients que le plan a de degrés de
liberté est refusé avec la raison. L'erreur était interne.

Trois points de plus, vus en passant par la reprise.

Interaction sans effet principal. `survfit()` refuse
`coxph(~ age + age:sex)`, alors que la g-computation y est définie : on
prédit avec `sex` fixé à chaque niveau. Les colonnes sortent maintenant.
Sur `lung` à 365 jours, f contre m : 37,9352 jours et -0,1801 de risque,
égaux à un calcul à la main (risque de base d'Efron écrit sans
survival). Un `survreg()` reçoit la ligne de la variable, absente en
0.14.1 (38,7106 et -0,1788, égaux à l'intégrale faite à la main).

Contrastes portés par le facteur. Dans survival 3.8.13,
`model.matrix.coxph()` passe `constrasts.arg` à `model.matrix()` quand
le modèle a un terme `strata()` ou `cluster()` : les contrastes du
facteur sont perdus, avec l'avertissement « contrasts dropped from
factor ». La 0.14.1 affichait alors des chiffres d'un autre codage :
pour un Cox stratifié à facteur `contr.sum()`, -26,96 et -75,04 jours
là où le codage de traitement donne -24,30 et -69,27, et sous
`vcov = "CR0"` 0,145 et 0,109 là où `coxph(cluster = )` donne 0,118 et
0,117. Le tableau garde maintenant le codage de l'ajustement.

`cluster()` dans un modèle rms. `cph()` prend `rms::cluster(g)` pour
une covariable, `ols()` et `lrm()` écartent `cluster(g)` sans le dire.
Dans les trois cas la variance n'est pas groupée, et le tableau
avertit.

Prédicteur transformé (quatrième passe, 2026-12-29). La 0.14.1 ne
donnait aucune ligne RMST ni différence de risque à `log(x)`,
`I(x/10)`, `poly()` ou `ns()`, et le disait en note. Ces termes ont
maintenant leur ligne, à la place et sous le nom que prend leur AME,
par les mêmes fonctions. Le contraste est celui d'une variable
numérique : une unité de plus de la variable des données. Sur `lung`,
`coxph(~ log(age) + sex)` à 365 jours : -1,2498 jour et 0,0058 de
risque par année d'âge, égaux au calcul à la main. Un terme dont la
valeur dépend des autres lignes (`cut(x, 3)`, `I(x - mean(x))`) reste
sans ligne, et la note le nomme.

Codage posé par option. Un modèle ajusté sous
`options(contrasts = c("contr.sum", "contr.poly"))` puis mis en tableau
sous l'option par défaut donne les colonnes de son propre codage
(écart de 6e-14 avec le codage de traitement). La 0.14.1 décalait le
RMST d'un Cox stratifié jusqu'à 5,8 jours.
