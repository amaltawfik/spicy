# ADR 2026-12-31 : un ajustement est dit arrêté avant son maximum à partir de 0,1 erreur type

**Statut** : décidé sous délégation le 31.12. Fixe le seuil d'un contrôle
introduit dans ce cycle (ADR du 30.12 sur les erreurs types et les unités).
Rien de publié ne change : la 0.14.1 n'avait pas ce contrôle.

## Contexte

`optim()` et nnet arrêtent une recherche quand un pas gagne moins de 1e-8 du
critère, et mlogit réduit ses pas jusqu'à un gain de cet ordre. Avec un
prédicteur dont les valeurs sont loin de 0 pour leur dispersion (une année
civile, un revenu en milliers), un pas gagne aussi peu loin du maximum. Le
moteur dit alors avoir convergé, et le tableau montrait des coefficients et des
erreurs types pris ailleurs qu'au maximum, sans un mot.

Le cycle a ajouté une mesure : la distance des estimations au maximum, en
erreurs types. Le pas de Newton de l'un à l'autre est V g, avec g le score aux
estimations et V leur variance. Sa longueur vaut sqrt(g' V g), et aucun
coefficient n'est plus loin de sa valeur au maximum que cette longueur, comptée
en erreurs types. Au-delà d'un seuil, la note du tableau le dit (« gradient non
nul au point d'arrêt, jusqu'à x % d'une erreur type avant le maximum ») et un
avertissement est émis. Le seuil avait été posé à 0,05.

En rejouant la suite, un `multinom(working ~ age)` ordinaire (1 200 lignes, âge
de 25 à 75 ans, réglages de nnet) s'est trouvé à 0,059 : il avertissait. Il
fallait savoir si 0,05 sépare les ajustements sains des autres.

## Décision

Le seuil est 0,1 erreur type (`.MAXIMUM_REACHED`, commit `649b73cf4`). Il vaut
pour la note et pour l'avertissement : il n'y a qu'un palier. Le message donne
la distance mesurée. L'aide de `table_regression()` le dit ainsi : « The note
and the warning give it when it is over 10% of a standard error: the
log-likelihood is then more than 0.005 under its maximum, and a p-value of 0.05
can change by more than 0.01. »

## Étalons

Tous exécutés par le lot 35b le 31.12 (sorties `185_table.out`, `183_1.out` à
`183_3.out`, `184_ordinary2.out`, `186_sim_n.out`, `188_sim_weak.out`).

Ajustements de la suite de tests : les 172 fichiers qui touchent une de ces
classes, hors Stan, soit 1 784 modèles donnés à `table_regression()`, dont 408
distincts à la tolérance d'origine de leur moteur et dits convergés par lui.

| Classe | Ajustements | > 0,05 | > 0,1 | > 0,25 | > 0,5 | > 1 | Médiane | Maximum |
|---|---|---|---|---|---|---|---|---|
| multinom | 80 | 2 | 1 | 0 | 0 | 0 | 0,0001 | 0,107 |
| polr | 116 | 2 | 2 | 1 | 0 | 0 | 0,00004 | 0,49 |
| svyolr | 20 | 0 | 0 | 0 | 0 | 0 | 0,00004 | 0,006 |
| zeroinfl | 52 | 0 | 0 | 0 | 0 | 0 | 0,00002 | 0,014 |
| hurdle | 22 | 0 | 0 | 0 | 0 | 0 | 0,00001 | 0,018 |
| flexsurvreg | 33 | 0 | 0 | 0 | 0 | 0 | 0,00003 | 0,006 |
| mlogit | 73 | 2 | 1 | 1 | 1 | 1 | 0 | 1,8 |
| betareg à support étendu | 12 | 1 | 1 | 1 | 1 | 1 | 0,000002 | 5,7 |
| Total | 408 | 7 | 5 | 3 | 2 | 2 | | |

Cinq des sept ajustements au-delà de 0,05 sont dans des tests écrits pour ce
cas (une année, un prix changé en année). Les deux autres sont des modèles
simples, à 0,059 et 0,083.

Le maximum du betareg à support étendu est mesuré avec la variance tirée de la
vraisemblance. Avec le Hessien que le moteur laisse à `optim()`, la même
distance sortait à 0,83 (voir la fiche du 30.12 sur le betareg à support
étendu).

Modèles ordinaires à prédicteurs bruts, aux réglages du moteur (22 modèles :
multinom, polr, zeroinfl et hurdle sur housing, iris, birthwt, Womenlf, Chile,
BEPS, Salaries, GSSvocab, WVS, bioChemists, Ornstein) : distance maximale
0,0043. Plus grand changement d'une valeur p affichée une fois l'ajustement
amené à son maximum : de 0,3640 à 0,3643.

Simulation à âge brut (n de 300 à 5 000, pente de 0 à 0,02). multinom : 4 360
ajustements, 8 au-delà de 0,05, 3 au-delà de 0,1, aucun au-delà de 0,25. Sept
des huit viennent d'une configuration, une issue à deux catégories avec l'âge
seul et sans effet à n = 1 200, où 3,5 % des tirages dépassent 0,05. polr,
zeroinfl et hurdle : 480 ajustements, aucun au-delà de 0,05, maximum 0,007.

Ce qu'une distance fait au pire à une valeur p de 0,05 (z = 1,96 déplacé de la
distance, erreur type inchangée) :

| Distance | p va de | à |
|---|---|---|
| 0,05 | 0,0444 | 0,0561 |
| 0,1 | 0,0394 | 0,0629 |
| 0,25 | 0,0271 | 0,0873 |
| 0,5 | 0,0139 | 0,1443 |
| 1 | 0,0031 | 0,3371 |

Sur les 303 coefficients de la suite dont p est entre 0,01 et 0,10, l'écart
mesuré une fois l'ajustement amené à son maximum est de 0,002 au plus.

## Pesée

À 0,05, un `multinom()` simple aux réglages de nnet avertit. Un avertissement
qui sort sur des modèles sains s'apprend à ignorer. L'aide de lme4 le dit de
son propre contrôle de gradient : « the magnitude of the scaled gradient
increases with sample size, so that warnings will occur even for apparently
well-behaved fits with large data sets » (`?lme4::convergence`, section
Details, lme4 2.1.0). La distance mesurée ici est en erreurs types et ne grandit
pas avec l'échantillon, mais un seuil trop bas produit le même effet.

À 0,25, une valeur p de 0,05 peut valoir 0,027 ou 0,087 sans que le tableau le
dise. C'est trop.

Deux paliers, une phrase de note dès 0,05 et l'avertissement plus haut, ont été
écartés. Une note de tableau destinée à la publication n'a pas à signaler un
écart qui ne change aucun chiffre lu, et deux seuils demandent deux
explications.

0,1 sépare les deux populations mesurées : les ajustements ordinaires sont tous
sous 0,018, les cas qui ont motivé le contrôle sont à 0,1 et au-delà. À ce
seuil une valeur p de 0,05 reste entre 0,039 et 0,063.

Ce seuil est aussi celui que la littérature sur l'imputation multiple retient
pour un bruit numérique acceptable. White, Royston et Wood (2011, section 7.3,
p. 388) donnent pour repères une erreur de Monte-Carlo d'environ 10 % de
l'erreur type du coefficient, d'environ 0,1 sur la statistique de test et
d'environ 0,01 sur une valeur p de 0,05. Ils concluent : « We suggest that
these often provide an adequate level of reproducibility in practice. » L'appui
vaut par analogie : la règle a été écrite pour le bruit d'une imputation
multiple. L'ordre de grandeur et l'effet sur la valeur p sont les mêmes.

## Limites

- Le contrôle ne répare rien. Le tableau montre l'ajustement tel qu'il est et
  dit où il s'est arrêté. Amener le modèle à son maximum revient à
  l'utilisateur (tolérance plus stricte, prédicteur centré ou changé d'unité).
- Entre 0,05 et 0,1, le tableau ne dit rien. Un coefficient peut y être à un
  dixième d'erreur type de sa valeur au maximum.
- La distance est un pas de Newton. Près du maximum elle est exacte au second
  ordre. Loin de lui, elle donne un ordre de grandeur.
- Le contrôle vaut pour les classes dont le score se calcule sur les données de
  l'ajustement, les huit de la table à ce jour. Les autres gardent le verdict de
  leur moteur.
- Le point d'arrêt d'un optimiseur dépend de l'arithmétique de la plateforme.
  Les tests qui doivent déclencher le message sont construits à 0,3 erreur type
  au moins par un arrêt explicite, ceux qui doivent se taire sont amenés à leur
  maximum.

## Références

- White, I. R., Royston, P. et Wood, A. M. (2011). Multiple imputation using
  chained equations: Issues and guidance for practice. *Statistics in Medicine*,
  30(4), 377-399. DOI 10.1002/sim.4067. Section 7.3, p. 388, lue dans la copie
  de la bibliothèque (clé `white2011multiple`).
- van Buuren, S. (2012). *Flexible Imputation of Missing Data*, 1re éd.,
  section 2.7, p. 50 (clé `vanbuuren2012flexible`) : reprend les trois repères.
- StataCorp (2025). *Stata 19 Multiple-Imputation Reference Manual*, [MI] mi
  estimate, exemple 6 : reprend les repères en les attribuant à White et al.
- lme4 2.1.0, page d'aide `convergence`, section Details.
