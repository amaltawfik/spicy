# ADR 2026-12-30 : des erreurs types qui ne dépendent pas de l'unité des prédicteurs

**Statut** : décidé sous délégation le 30.12. Corrige des défauts publiés par
la 0.14.1.

## Contexte

Un revenu écrit en francs ou en milliers de francs donne le même modèle. Le
coefficient et son erreur type sont multipliés par 1000, le test ne bouge pas.
Pour neuf classes, l'estimation suivait et l'erreur type ne suivait pas, sans
un mot le plus souvent. Avec un revenu de moyenne 3000 et d'écart type 1000,
l'erreur type d'un `polr` était la moitié de la bonne, celle d'un `multinom` le
tiers.

Le tableau lisait `vcov()` du package d'origine. Deux causes, au même endroit :

- L'inversion. L'information d'un coefficient croît avec le carré de l'unité
  de son prédicteur. nnet, MASS et survey prennent une pseudo-inverse, qui met
  à 0 les valeurs singulières sous 1,5e-8 fois la plus grande : celles des
  autres coefficients. flexsurv relève les petites valeurs propres de la
  variance, maxLik rend des variances infinies quand les valeurs propres
  s'étalent sur plus de 1e12.
- La dérivation. `optim()`, glmmTMB et lme4 dérivent leur critère avec un pas
  fixe sur chaque coefficient. Sur un revenu de 3000, un pas de 1e-3 déplace le
  prédicteur linéaire de 3.

Mesuré par classe, un prédicteur de moyenne 3u et d'écart type u contre le
même à u = 1 :

| Classe | u = 1000 | u = 100 000 | Année (2015, 3) |
|---|---|---|---|
| `polr` | moitié de la bonne | arrêt | fausse |
| `multinom` | tiers de la bonne | tiers | fausse |
| `zeroinfl`, `hurdle` | vides ou 10 à 70 % à côté | arrêt ou vides | |
| `flexsurvreg` Weibull | 4 à 5 % | 30 à 36 fois la bonne | |
| `flexsurvreg` log-logistique | 65 % trop petite | | |
| `selection` | juste | infinie, p = 1 | infinie, p = 1 |
| `svyolr` | 12 % à u = 300 | | |
| `glmmTMB` Poisson | 1,8 fois la bonne | | |
| `glmmTMB` binomial | 32 % trop grande | 28 % | |
| `glmer` | 0,7 % | | 93 % trop petite (binomial) |

Un fit lme4 sous `autoscale = TRUE`, que lme4 conseille pour un prédicteur en
grandes unités, était lu en unités centrées et réduites : AME sans rapport avec
celles des données, coefficient multiplié par l'écart type quand le modèle n'a
qu'un prédicteur.

## Décision

- Une seule source de la variance d'un ajustement, `.fit_vcov()`. Les erreurs
  types classiques, la matrice du milieu d'un sandwich, les AME, les tests de
  Wald, les points de coupure et les tableaux d'imputation la lisent. Elle vaut
  `vcov(fit)`, sauf pour les classes dont `vcov()` dépend des unités.
- L'inversion se fait après mise à l'unité de la diagonale. Une information
  singulière à cette échelle laisse les erreurs types vides, avec un
  avertissement.
- L'information est exacte quand elle peut l'être : forme fermée pour `polr`
  et `svyolr`, somme de nnet réécrite pour `multinom`, dérivée des
  prédicteurs linéaires pour `zeroinfl`, `hurdle` et `flexsurvreg`. Un pas de
  1e-3 sur un prédicteur linéaire est petit quelles que soient les unités.
- Chaque calcul vérifie d'abord que la vraisemblance recalculée est celle que
  l'ajustement a gardée, à 1e-8 près. Un cadre de données modifié depuis
  l'ajustement est refusé avec sa raison.
- glmmTMB et `glmer` : les dérivées secondes gardées par l'ajustement sont
  contrôlées à l'entrée du tableau, et recalculées quand elles ne tiennent pas.
- Un fit lme4 sous `autoscale = TRUE` est ramené aux unités des données dès son
  entrée.
- Aucune fonction qui écrit dans un fit lme4 n'est évaluée sur le modèle de
  l'utilisateur. La fonction de déviance que donne `getME(fit, "devfun")` et le
  profil d'un `glmer` partagent les objets de référence du fit (lme4 2.1.0) :
  après un point autre que l'optimum, `ranef()` et les prédictions sur de
  nouvelles données sont ceux de ce point. Le contrôle des dérivées secondes
  et `re_ci = "profile"` travaillent sur une copie, `.merMod_copy()`.

## Étalons

- Le même modèle ajusté à u = 1, ses erreurs types multipliées par l'unité.
- `ordinal::clm()`, dont le hessien est analytique, pour `polr` et `svyolr`.
- `survey` : la variance des scores sous le plan reste la sienne, seule la
  matrice de l'information est remplacée.
- Un `glmer` et un `lmer` gardent `ranef()`, leurs prédictions sur de nouvelles
  données et leurs valeurs ajustées après un tableau, avec AME ou intervalles
  profilés. L'intervalle profilé du tableau est celui de `confint()` de lme4
  sur un fit jumeau.

## Pesée

1 029 lignes ajoutées et 385 retirées dans `R/` (28 fichiers), 757 lignes de
tests ajoutées. Un fichier neuf, `R/vcov_fit.R`.

1. Une variance propre à spicy pour les classes en défaut. Retenue. Les
   packages concernés n'ont pas de calendrier de correction, et la page d'aide
   de `polr()` présente la limite comme une condition d'emploi.
2. Avertir et renvoyer l'utilisateur à une mise à l'échelle. Écarté :
   l'estimation est bonne et tout ce qu'il faut pour la bonne erreur type est
   dans l'ajustement.
3. Réajuster le modèle sur des prédicteurs réduits. Écarté : plus lent, et les
   coefficients du tableau ne seraient plus ceux de l'ajustement reçu.

## Limites

- Un ajustement qui échoue ou s'arrête avant le maximum n'est pas réparé :
  `svyolr()`, `clmm()`, `flexsurvreg()` à loi gamma ou gamma généralisée, et
  `lmer()` à pente aléatoire en grandes unités. `polr()` et `multinom()` sur
  une année non centrée annoncent une convergence et s'arrêtent à 0,2 et
  0,6 erreur type du maximum, sans le dire.
- Les classes ajustées par Stan ne sont pas concernées : leur erreur type est
  l'écart type des tirages.

## Références

Pages d'aide citées : `?MASS::polr` (« for reliable results the model matrix
should be sensibly scaled with all columns having range the order of one ») et
`?nnet::multinom` (variables « roughly scaled to [0,1] »).
