# ADR 2026-12-27 : l'offset dans les variances robustes

**Statut** : correction d'un défaut publié dans la 0.14.1, faite sous
délégation. Trouvé le 27.12 en préparant la variance robuste de VGAM.

## Contexte

`sandwich:::estfun.polr()` et `estfun.clm()` prennent X bêta pour
prédicteur linéaire et laissent l'offset dehors. Avec un offset, les
scores ne somment plus à zéro et l'erreur type par grappes est fausse.

Le lot a balayé toutes les classes qui passent par des scores ou des
résidus d'un autre package, en sommant les scores d'un ajustement avec
offset. Sains : `lm`, `glm`, `glm.nb`, `multinom`, `survreg`, `tobit`,
`betareg`, `zeroinfl`, `hurdle`, `coxph`, `glmmTMB`, `gam`, `ols`, `cph`
et `Glm` de rms, `ivreg::ivreg()`. Fautifs : `polr` et `clm` (sandwich),
`lrm` (rms garde ses prédicteurs linéaires sans l'offset), `lmer`
(clubSandwich prend y - X b pour résidu) et `AER::ivreg()` (ses résidus
laissent l'offset dehors).

Mesuré sur l'arbre de la 0.14.1, 600 lignes, 40 grappes, offset uniforme
entre 0 et 3, erreur type affichée rapportée à celle du sandwich fait à la
main :

- `polr` et `clm`, pente : 1,25 (logit), 3,96 (probit), 0,98 (cloglog).
- `lrm` sous CR0 : 2,18 pour la constante, 1,18 pour la pente.
- `lmer` sous CR1 et CR2 : 1,77 pour la constante, 1,43 pour la pente.

La 0.14.1 refusait toute variance robuste d'un `ivreg` : ce cas-là n'a
pas été publié.

## Décision

- `polr`, `clm` : spicy forme les scores lui-même, par les formules de
  sandwich écrites sur X bêta + offset. Seulement quand l'ajustement a un
  offset. Sans offset, les scores restent ceux de sandwich.
- `lrm` : l'offset est ajouté aux prédicteurs linéaires que lit
  `rms::robcov()`.
- `lmer` : clubSandwich reçoit une copie de l'ajustement dont la réponse a
  perdu l'offset. Les estimations et la variance du modèle ne changent
  pas, et l'ajustement de l'utilisateur n'est pas touché.
- `ivreg` : les résidus sont repris comme y - X b - offset, quel que soit
  le package qui a ajusté.
- Un lien pour lequel sandwich n'a pas de scores (`polr` en loglog) reste
  refusé, avec le message de spicy.

Même lot : `"HC2"` à `"HC5"` s'ouvrent pour un ajustement
d'`ivreg::ivreg()`, avec le levier de la seconde étape, celui
d'`estimatr::iv_robust()`. Un ajustement d'`AER::ivreg()` les refuse : son
levier vient des deux étapes et les erreurs types s'écartent jusqu'à 6 %.

## Vérification

Rejoué le 27.12 sur l'arbre du lot, mêmes données :

- `polr` et `clm`, trois liens, avec et sans poids : l'erreur type du
  sandwich fait à la main (scores et hessienne par numDeriv), à six
  chiffres. Sans offset, rien ne bouge.
- `lrm` : celle du `glm()` jumeau par `sandwich::vcovCL()`, à six chiffres.
- `lmer` : celle du modèle ajusté sur y - offset, à six chiffres.
- `ivreg` avec offset : celle du modèle sur y - offset, pour les deux
  packages. HC2 et HC3 d'un ajustement d'ivreg : `iv_robust()` à 1e-15,
  pondéré compris.

Scores de `polr` et `clm` contre le gradient numérique : 1e-10. Pour un
`clm` en cauchit, dont les probabilités stockées s'écartent de
`pcauchy()`, 8e-6.

## Pesée

94 lignes nettes pour l'offset, dont 47 pour `polr` et `clm`, et 30 pour
HC2 à HC5. Refuser toute variance robuste d'un modèle avec offset aurait
tenu en dix lignes, au prix d'un refus là où la 0.14.1 répondait. Les
scores sont les formules de sandwich avec un terme de plus. Un test
vérifie qu'ils égalent ceux de sandwich quand l'offset vaut zéro : si
sandwich corrige ses méthodes, la branche peut partir.

## Amont

Signalement prêt pour sandwich (`dev/upstream`, non posté). À vérifier
par appel minimal avant de rédiger : les prédicteurs linéaires de `lrm`
lus par `robcov()`, les résidus d'un `lmer` avec offset dans clubSandwich.

## Poids et dispersion dans le CR0 de rms

Second défaut publié, vu par le balayage et corrigé dans la même
livraison. `rms::robcov()` (rms 8.3.0) laisse les poids hors des scores
d'un `ols`, d'un `lrm` et d'un `cph`. Pour un `Glm` à dispersion estimée,
ses scores et son « pain » ne prennent pas la même dispersion, avec ou
sans poids.

spicy forme le sandwich lui-même dans ces cas, sur des scores pondérés.
Pour `ols` et `Glm`, le pain est pris sans dispersion. Un `ols`, un `lrm`
ou un `cph` sans poids garde le calcul de `robcov()`, dont le résultat ne
change pas.

Rejoué le 27.12, 600 lignes, 40 grappes, poids entre 0,5 et 1,5, contre
le jumeau de chaque classe (`sandwich::vcovCL(type = "HC0",
cadjust = FALSE)` d'un `lm` ou d'un `glm`, variance de
`coxph(cluster = )`) :

- `ols` et `Glm` (Gamma log et inverse, binomial) : l'erreur type du
  jumeau à 1e-15, pondéré ou non.
- `lrm` : 1e-7. `cph` : 4e-7 pondéré, 8e-7 sans poids.
- Ce que `robcov()` rendait pour la constante d'un modèle pondéré :
  0,1609 au lieu de 0,1599 (`ols`), 0,0899 au lieu de 0,0868 (`lrm`).
  Pour la pente d'un `cph` : 0,0407 au lieu de 0,0431.
- `Glm` Gamma sans poids : 0,0266 rendu par `robcov()` pour 0,0254 en lien
  inverse. Ce nombre change par rapport à la 0.14.1.
- Poids et offset ensemble sur un `lrm` : le jumeau à 2e-7. Les AME sous
  CR0 suivent (erreurs types du `glm` à cinq chiffres).

29 lignes nettes. Refuser le CR0 des ajustements pondérés aurait retiré
une réponse que la 0.14.1 donnait.

## Limites

- Un ajustement pondéré déjà passé par `rms::robcov()` garde, sous le
  `vcov` par défaut, la variance que rms lui a donnée.
- Les erreurs types classiques d'un ajustement d'AER avec offset sont
  celles de son `summary()`, que l'aide signale.
