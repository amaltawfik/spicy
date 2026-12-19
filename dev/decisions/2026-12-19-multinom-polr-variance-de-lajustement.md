# ADR 2026-12-19 — multinom et polr : la variance se calcule sur ce que l'ajustement garde

**Statut** : décidé sous délégation le 19 décembre 2026, pendant
l'intégration des lots du 18.12, mesuré et codé le même jour, à relire
par Amal.

## Contexte

`nnet::multinom()` et `MASS::polr()` ne gardent pas leur hessien, sauf
si le modèle est ajusté avec `Hess = TRUE`. Leurs méthodes `summary()`
et `vcov()` le recalculent au moment où elles sont appelées, sur les
données nommées dans l'appel du modèle, relues à ce moment-là.

- `vcov()` d'un multinom appelle `multinomHess()` sur
  `model.matrix(fit)` : les données relues, codées avec les contrastes
  par défaut. L'argument `contrasts` de l'ajustement n'y entre pas.
  sandwich construit ses scores sur la même matrice. L'ajustement ne
  garde pas son cadre de modèle (`model = FALSE` par défaut).
- `vcov()` d'un polr réajuste le modèle : `update(fit, Hess = TRUE,
  start = ...)`, évalué dans son propre environnement. L'ajustement
  garde son cadre de modèle (`model = TRUE` par défaut), que ce
  réajustement n'utilise pas.

Des données modifiées depuis l'ajustement donnent donc les erreurs types
d'un autre modèle, sans message. Rejoué sur la 0.14.1 (nnet 7.3-21, MASS
7.3-66, sandwich 3.1-3, marginaleffects 1.0.0) :

| Cas | Tableau de la 0.14.1 |
|---|---|
| multinom, facteur à deux niveaux codé en somme par l'argument `contrasts` | erreur type 0,130 au lieu de 0,065, celle de l'AME 0,045 au lieu de 0,022 |
| multinom, données triées après l'ajustement | erreurs types déplacées de 20 % au plus |
| multinom, lignes retirées après l'ajustement | aucun message |
| multinom ajusté dans une fonction, formule passée en argument | erreur R « objet 'f' introuvable » |
| polr, lignes retirées après l'ajustement | erreurs types décalées de 45,5 % |
| polr, prédicteur doublé après l'ajustement | 0,0232 au lieu de 0,0464 |
| polr ajusté dans une fonction, données retirées, modèle lu depuis un fichier, colonne aliasée | erreur R |

Le pseudo-R² d'un multinom avait trois défauts de la même famille, eux
aussi dans la 0.14.1. Le modèle nul lisait la réponse comme un vecteur
de catégories et laissait l'offset de côté.

| Ajustement | 0.14.1 | Valeur juste |
|---|---|---|
| matrice de comptes (`MASS::housing`) | McFadden −5,95, Nagelkerke −1e54, catégorie de référence absente de la note | 0,04 et 0,10, ceux des mêmes comptes donnés en poids |
| modèle binaire avec offset | 0,11 | 0,08 |
| `censored = TRUE` | 0,63 | 0,08 |

## Décisions

1. **Modèle nul d'un multinom.** La réponse et les poids se lisent sur
   l'ajustement (`residuals + fitted.values`, `weights`), pas sur les
   données de l'appel. Une matrice de comptes prend le total de ses
   colonnes, les catégories sont les colonnes et la première est la
   référence. Avec un offset ou `censored = TRUE`, le modèle à
   constantes seules est réajusté sur ces valeurs. L'offset se lit dans
   les données, sur des lignes contrôlées par les valeurs ajustées.
2. **Plan d'un multinom.** Avant de lire une erreur type, le package
   recalcule les probabilités de l'ajustement sur la matrice que nnet
   reconstruit et les compare à celles que l'ajustement garde
   (`.multinom_design_state()`, tolérance 1e-6 pour des écarts mesurés
   de 1e-13 au plus sur la bonne matrice et de 1e-2 au moins sur une
   autre). Si elles diffèrent, le tableau est refusé avec la cause :
   contrastes autres que ceux de la session, données qui ne sont plus
   celles de l'ajustement ou données introuvables. Un ajustement fait
   avec `Hess = TRUE` garde son hessien et se lit tel quel. Il passe le
   même contrôle pour une variance par grappes, dont les scores
   reposent sur la matrice reconstruite.
3. **Hessien d'un polr.** Un polr sans `Hess = TRUE` n'est plus réajusté
   par MASS. Le hessien est évalué aux estimations sur le cadre de
   modèle que l'ajustement garde, par un appel public :
   `MASS::polr(..., start = c(coefficients, zeta), Hess = TRUE,
   control = list(maxit = 0))` sur la réponse, la matrice de plan, les
   poids et l'offset de `fit$model`. Avec `maxit = 0`, `optim()` rend le
   hessien au point de départ. Le hessien est posé sur l'ajustement,
   donc les seuils, la variance sandwich, l'intervalle de profil et
   l'AME lisent la même matrice. Le tableau est refusé quand
   l'ajustement ne garde ni hessien ni cadre de modèle (`model = FALSE`
   sans `Hess = TRUE`). Il l'est aussi quand la déviance aux estimations
   sur le cadre n'est pas celle de l'ajustement (tolérance relative
   1e-8, écart mesuré nul).

## Mesures après correctif

- Modèle nul d'un multinom : écart relatif de 5e-15 au plus avec le
  modèle jumeau (comptes donnés en poids), de 8e-9 avec le chemin
  `glm()` pour le modèle binaire avec offset, de 8e-10 avec un étalon
  calculé par `optim()` pour l'offset en matrice et pour
  `censored = TRUE`.
- Plan d'un multinom : avec le codage en somme, l'erreur type de
  l'ajustement fait avec `Hess = TRUE` égale la moitié de celle du
  codage traitement à 6e-7 près. C'est l'étalon du test.
- Hessien d'un polr : sur 23 ajustements (cinq liens, poids, poids
  nuls, `subset`, offset, interactions, contrastes posés sur les données
  ou par `options()`, lignes manquantes, colonne aliasée), les erreurs
  types égalent celles du même modèle ajusté avec `Hess = TRUE` à 3e-14
  près. Le réajustement de MASS s'en écarte de 9e-6 au plus (lien
  cauchit). Durée égale (0,05 s).

## Pesée

Les deux modèles ne reçoivent pas la même réponse, parce qu'ils ne
gardent pas la même chose.

Un polr garde son cadre de modèle. Le servir coûte 103 lignes dans
`R/regression_frame_ordinal.R`, dont 45 de code, et un fichier de tests
de 264 lignes, à peu près la taille du refus envisagé d'abord. Ce
refus aurait touché l'appel par défaut de `polr()`, celui de la plupart
des utilisateurs, alors que rien ne manque pour calculer juste.

Un multinom ne garde par défaut ni hessien ni cadre de modèle. Quand
ses données ont changé, il n'existe plus rien sur quoi calculer : le
refus est la seule réponse juste et son remède tient en un argument
(`Hess = TRUE`). Pour l'argument `contrasts`, le package pourrait
calculer lui-même le hessien avec les contrastes de l'ajustement, par la
forme close de l'information d'un logit multinomial. Non retenu : ce
serait un second calcul du hessien à tenir en accord avec celui de nnet
(`summ`, `censored`, poids) pour un argument rare, alors que deux
remèdes gardent le modèle (poser les contrastes sur les facteurs des
données ou ajuster avec `Hess = TRUE`). À rouvrir si un utilisateur le
demande.

Dans `R/regression_frame_multinom.R`, le modèle nul et le contrôle du
plan ajoutent 204 lignes, commentaires compris, et le refus 98. Les
deux fichiers de tests font 338 et 318 lignes.

## Limites laissées

- Un polr ajusté avec `model = FALSE` et `Hess = TRUE` se lit tel quel,
  mais son modèle nul se calcule encore sur les données relues.
  `model.frame()` échoue sur un tel ajustement (MASS 7.3-66).
- nnet s'arrête sur `Hess = TRUE` avec un offset (7.3-21). Le message
  du refus ne propose donc pas ce remède à un multinom qui a un offset.

## Candidats amont

Rien n'est posté.

- nnet : `multinomHess()` appelé sans `Z` reconstruit la matrice avec
  les contrastes par défaut, sur des données relues. `Hess = TRUE`
  échoue avec un offset.
- sandwich : `estfun.multinom()` reconstruit la matrice avec les
  contrastes par défaut.
- MASS : `vcov.polr()` réajuste sur des données relues, sans contrôle.
  Il échoue pour un modèle ajusté dans une fonction ou avec une colonne
  aliasée. `polr(contrasts = list(...))` échoue aussi.
