# ADR 2026-12-31 : les erreurs types de la partie aléatoire d'un `lme()` sont recalculées quand la matrice de nlme est imprécise

**Statut** : décidé sous délégation le 31.12, sur l'enquête du lot 45. Corrige
un comportement publié (0.14.1) et remplace la règle « spicy displays what nlme
estimates » de l'aide de `table_regression_mixed`.

## Contexte

Les erreurs types et les intervalles des écarts types et des corrélations d'un
`lme()` viennent de `fit$apVar`, la matrice de covariance approchée des
paramètres de variance, par `nlme::intervals()`. nlme l'obtient en dérivant sa
log-vraisemblance par différences finies (`fdHess`), avec un pas relatif de
6e-6 fois le paramètre et de 3e-7 au minimum (`.relStep` de `lmeControl()`).

Quand un paramètre est proche de 0 sur l'échelle de l'ajustement, ce pas est
trop court et l'erreur d'arrondi domine la dérivée seconde. C'est le cas d'une
corrélation proche de 0. C'est aussi celui d'un écart type proche de 1, dont le
logarithme est proche de 0. L'erreur grandit avec le nombre de lignes, parce
que la log-vraisemblance grandit avec lui. La matrice peut aussi sortir non
définie positive : nlme rend alors la chaîne « Non-positive definite
approximate variance-covariance », et le tableau n'a ni erreur type ni
intervalle.

L'aide publiée disait que l'erreur pouvait atteindre « several percent » et
conseillait `lmeControl(.relStep = 1e-4)`. Les deux sont faux : l'erreur
dépasse 100 %, et un pas plus long déplace l'erreur au lieu de la supprimer.

## Décision

Le tableau garde la matrice de nlme quand elle est exacte et la recalcule
sinon.

1. Elle est gardée quand l'ajustement a le pas par défaut de nlme et que
   l'arrondi prévu ne dépasse pas 0,2 % d'une erreur type. La prévision est
   ½·SE²·eps·|logLik|/pas².
2. Sinon, c'est-à-dire quand `apVar` est une chaîne, quand l'arrondi prévu
   dépasse le seuil ou quand l'utilisateur a écrit un `.relStep`, le modèle est
   réajusté deux fois par son appel, à `.relStep` 3e-4 et 1e-3. La matrice
   d'information est extrapolée linéairement à pas nul, puis posée sur une
   copie de l'ajustement avant `nlme::intervals()`. Erreurs types, intervalles
   et note suivent ensemble.
3. Le recalcul n'est pris que si les paramètres et la log-vraisemblance des
   réajustements sont ceux de l'ajustement.
4. Si les données ont disparu ou changé, ou si le contrôle du point 3 échoue,
   le tableau garde la matrice de nlme et avertit (`spicy_caveat`) quand elle
   était signalée par le point 2.
5. Aucun réajustement n'a lieu quand le tableau n'a pas les lignes des effets
   aléatoires (masquées ou absentes d'un tableau sans la colonne `"b"`), sous
   `lmeControl(apVar = FALSE)`, qui est un choix, ni pour un ajustement au
   bord, qui n'a pas d'erreur type. Dès que ces lignes existent, il a lieu,
   quelles que soient les colonnes montrées.

Le conseil `.relStep = 1e-4` est retiré de l'aide.

## Étalons

Tous exécutés par le lot 45 (scripts `v5` et `v8` à `v16` de son dossier).

Ajustements simulés `~ x | id`, comparés à `lme4::lmer()` sur le même modèle :

| Ajustements | Sans erreur type | Écart de plus de 5 % | Écart maximal |
|---|---|---|---|
| 160 de 150 et 600 lignes, ρ vrai 0 | 1 | 28 | 137 % |
| 48 de 10 000 lignes, ρ vrai 0, 0,3 et −0,5 | 7 | 25 | 136 % |

Exemple à 10 000 lignes : erreur type de la corrélation 0,0279 dans le tableau
et 0,1438 chez `lmer()`, intervalle [−0,028 ; 0,081] contre [−0,250 ; 0,300].
Sur un écart type d'un autre jeu : 0,257 contre 0,109. sleepstudy : 0,311
contre 0,325. La 0.14.1 affiche les mêmes nombres.

Dans les 53 cas à plus de 5 %, `lmer()` donne raison au réajustement à pas plus
long. Sur 14 autres modèles, `numDeriv` appliqué à une log-vraisemblance dense
écrite pour le contrôle, égale à celle de nlme à 1e-13, le confirme.

Un seul réajustement ne suffit pas. Avec `.relStep = 1e-4`, l'erreur type de
l'écart type résiduel d'un `varPower` sort 3,4 à 3,9 % trop petite, alors que
le pas par défaut y est juste à 0,25 %. Avec `varExp` sur une covariable en
centaines, elle perd 1,5 %. L'erreur croît à peu près en proportion du pas :
−25 % à 1e-3 pour `varPower`.

L'extrapolation à pas nul, sur 11 modèles avec `varExp`, `varPower`, `varIdent`
et `corAR1`, est à 0,08 % au plus de `numDeriv`. De bout en bout sur trois
jeux, l'erreur type du tableau est à 0,13 % au plus de celle de `lmer()`, et
les intervalles sont égaux à deux ou trois chiffres.

Seuil. Sous 0,2 % d'arrondi prévu, l'écart restant de la matrice de nlme est de
0,6 % au plus. Avec un seuil de 1 %, il monte à 4 %. Orthodont, Oats et Ovary
ne déclenchent rien, sleepstudy déclenche.

Contrôle du point 3 : sur 160 réajustements, paramètres et log-vraisemblance
sont identiques.

Chaîne « Non-positive definite ». Aux grands jeux elle est fausse : les 7 cas à
10 000 lignes redonnent une matrice et les erreurs types de `lmer()`. Aux
petits jeux à pente faible (12 groupes, 120 ajustements), 13 chaînes : 11 le
restent et `lmer()` n'a pas d'erreur type non plus, une redonne celles de
`lmer()` à 0,4 % près, la dernière est un ajustement au bord. Dans l'autre
sens, 3 matrices deviennent une chaîne, là où `lmer()` n'a pas d'erreur type.

Coût mesuré avant le codage :

| Lignes | Un réajustement | Tableau actuel | Ajout |
|---|---|---|---|
| 600 | 0,13 à 0,17 s | 1,4 à 1,9 s | environ 0,3 s |
| 5 000 | 0,6 s | 1,6 s | environ 1,2 s |
| 20 000 | 1,1 à 1,5 s | 2,9 s | 2,2 à 3 s |

## Pesée

Quatre voies ont été chiffrées.

- Corriger l'aide seule, environ 5 lignes : les nombres faux restent.
- Avertir seulement, environ 25 lignes : les nombres faux restent, avec un
  message.
- Écrire notre propre log-vraisemblance et la dériver par `numDeriv`, au moins
  60 lignes : 8 s à 5 000 lignes, et chaque structure de corrélation ou de
  variance est à couvrir une à une.
- Réajuster deux fois par l'API documentée de nlme et extrapoler, environ
  45 lignes dans `R/regression_frame_nlme.R` et 60 de tests : retenue.

Le défaut se voit dans un tableau (un intervalle cinq fois trop étroit), il est
mesuré, et la voie retenue reste petite. Elle n'ajoute aucune dépendance et ne
lit aucun objet interne de nlme.

Recalculer toujours aurait une règle de moins. Cela changerait au troisième
chiffre les intervalles des jeux d'exemple de nlme (Orthodont, Oats, Ovary),
que l'on compare à la sortie d'`intervals()`, sans rien corriger. La matrice de
nlme est donc gardée partout où elle est exacte.

Un `.relStep` écrit par l'utilisateur n'est pas respecté. L'erreur croît avec
le pas, et l'aide publiée conseillait 1e-4. Le recalcul est juste à 0,08 %.

## Limites

- Sans les données de l'ajustement, rien ne se recalcule : le tableau garde la
  matrice de nlme et avertit.
- Sous le seuil, l'erreur type peut s'écarter de 0,6 % de sa valeur exacte.
- Le déclenchement dépend d'une prévision. Près du seuil, deux plateformes
  peuvent choisir différemment, et l'erreur type affichée différer de 0,6 % au
  plus. Les tests sont construits loin du seuil, des deux côtés.
- `lme()` donne des erreurs types dans des ajustements au bord où `lmer()` n'en
  a pas (31 sur 120 petits jeux). La question d'une note « Singular fit » pour
  un `lme` est instruite à part.
- `lmeControl(natural = FALSE)` : les erreurs types des écarts types et de la
  corrélation restent vides sans raison dite, sauf quand l'arrondi prévu
  déclenche le recalcul (lu dans le code, non exécuté). Le correctif est écrit
  sur une branche, ses tests n'ont pas tourné.
- Sous `lmeControl(apVar = FALSE)`, les lignes n'ont ni erreur type ni
  intervalle. Aucune note ne le dit.
- Un bloc `pdIdent`, seul ou dans un `pdBlocked`, et un `pdCompSymm` dans un
  `pdBlocked` n'ont ni erreur type ni intervalle.

## Suite du 2026-12-31 : mesures après le codage

Commit `6961c6bd5`. Mesures du lot 45 sur une machine chargée, médiane de trois
passages.

| Données | Deux réajustements | Tableau avant | Tableau après |
|---|---|---|---|
| Orthodont, matrice de nlme gardée (arrondi prévu 0,036 %) | non faits | 1,70 s | 1,43 s |
| Orthodont, `.relStep = 1e-4` | 0,43 s | 2,47 s | 2,55 s |
| sleepstudy | 0,21 s | 2,46 s | 2,19 s |
| 600 lignes | 1,06 s | 4,39 s | 4,63 s |
| 5 000 lignes | 3,08 s | 4,93 s | 8,21 s |
| 20 000 lignes | 8,92 s | 7,88 s | 16,88 s |

Les baisses sont du bruit de mesure. Aux grands jeux, le coût dépasse
l'estimation faite avant le codage : le tableau d'un ajustement de 20 000 lignes
double de durée.

Précision de bout en bout. À 10 000 lignes, l'erreur type de la corrélation vaut
0,1436 pour 0,1438 chez `lmer()`. Sur sleepstudy, elle vaut 0,3250, celle de
`lmer()` à 3e-5 près. Sur les garçons d'Orthodont, où la matrice de nlme n'est
pas définie positive sous Windows, 0,6193 pour 0,6190.

Le contrôle du point 3 accepte un réajustement dont la log-vraisemblance est à
1e-4 près en absolu et les paramètres à 1e-4 près en relatif. L'écart mesuré est
nul sur 160 ajustements simulés et 13 cas réels.

L'avertissement du point 4 part quand la matrice est signalée par le point 2 et
que le recalcul échoue : données introuvables, réajustement arrêté sur une
erreur, modèle réajusté différent. Une matrice non définie positive sans
données garde la note existante, sans avertissement.

Un étalon de test a changé. Sur un modèle emboîté, la borne haute de
l'intervalle d'une corrélation passe de 0,229 avec la matrice de nlme à 0,201.
Ce cas n'a pas été comparé à `lmer()`.

## Références

- nlme 3.1.173, aide de `lmeControl()` (argument `.relStep`) et de `fdHess()`.
- Fiche du 30.12 sur les erreurs types et les unités, pour la règle commune :
  une erreur type à dérivée numérique se contrôle contre un second calcul.
