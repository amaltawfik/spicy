# ADR 2026-12-27 : variance robuste et par grappes d'un `vglm()`

**Statut** : second lot VGAM validé par Amal le 27.12 (AME, puis variance
robuste). Conception déléguée. Complète l'ADR du 26.12, qui refusait toute
variance robuste, et celui des AME du même jour.

## Contexte

Les classes jumelles (`polr`, `clm`, `multinom`, `glm`, `glm.nb`,
`glmmTMB`, `AER::tobit`) ont une variance par grappes dans spicy. Le même
modèle ajusté par `vglm()` n'en avait pas : sandwich et clubSandwich ne
lisent pas la classe.

## Décision

- Score par observation : la dérivée de la log-vraisemblance par rapport
  aux prédicteurs linéaires, que VGAM rend
  (`weights(fit, type = "working", deriv.arg = TRUE)$deriv`), fois la
  matrice du modèle vectoriel.
- Pain : l'information observée, par différences centrales du score en
  eta. C'est le pain de `polr`, de `clm` et de `glmmTMB`. L'information
  attendue de `vcov()` donne les mêmes erreurs types sous un lien
  canonique seulement : ailleurs elles s'écartent de celles des classes
  jumelles, jusqu'à 11 % pour les familles nommées et 38 % pour
  `zipoisson()` (mesures du lot).
- Types offerts : `"HC0"`, `"CR0"`, `"CR1"`. CR1 est CR0 fois G / (G - 1),
  la correction que spicy applique déjà aux modèles ajustés par maximum
  de vraisemblance.
- Refusés, chacun avec son motif : `"HC1"` (facteur défini pour un modèle
  à une équation), `"HC2"` à `"HC5"`, `"CR2"`, `"CR3"` (levier non défini
  pour plusieurs prédicteurs linéaires), `"CR1S"`, les grappes à deux
  voies, `"bootstrap"`, `"jackknife"`.
- Inférence en z, comme `polr` et `multinom`. `df = "clusters"` donne
  t(G - 1).
- Toute famille régulière est servie, voie générique comprise, sous deux
  garde-fous à l'exécution, chacun avec son refus : la somme des scores
  rapportée à la racine de la somme de leurs carrés (seuil 1e-2, maximum
  mesuré 1,3e-3 sur 49 ajustements de 33 familles, 0,4 pour un ajustement
  non identifié) et une information observée définie positive.
- Refusés aussi : une famille dont `summary()` de VGAM ne donne pas de
  valeur p (`laplace()`, vraisemblance non régulière), `vgam()` à termes
  lissés (scores pénalisés), `rrvglm`, les données imputées, un ajustement
  sans sa réponse ou sa matrice (`y.arg = FALSE`, `x.arg = FALSE`).
- Les AME reçoivent la matrice robuste par la méthode delta.

## Étalons

Du lot, `epsilon = 1e-12`, écart maximal d'un élément de la matrice
rapporté aux erreurs types : `clm` 8e-9, `polr` 2,4e-7, `multinom` 4e-9,
`glm` 9e-11, `AER::tobit` 1,8e-9, `glmmTMB` 6,6e-6, vraisemblances écrites
à la main de 3e-10 à 4,1e-7. Tolérance des tests : 1e-3.

Rejoué par moi sur la branche d'intégration, contre un sandwich formé du
gradient et de la hessienne numériques d'une log-vraisemblance écrite à la
main (n = 600, 40 grappes) :

- cumulatif logit, CR1 : 0,081966 et 0,173151 pour les deux pentes, par
  spicy pour le `vglm`, par spicy pour le `polr` et à la main ; seuils,
  HC0 et CR0 égaux à la main à six chiffres ;
- cumulatif probit pondéré, CR1 : égal à la main à six chiffres ;
- binomial négatif avec offset, HC0 et CR1 : égal à la main à six
  chiffres, pour un offset en vecteur comme pour un offset en matrice ;
- `poissonff()` pondéré avec offset, CR0 : écart de 1,7e-9 avec
  `sandwich::vcovCL()` du `glm` ;
- AME sous CR1 : écart de 2,2e-5 avec celles du `polr`.

## Pesée

224 lignes nettes de `R/` hors aide, dont 180 de code, pour 150 à 180
prévues et un seuil de 240. Aucune dépendance nouvelle, aucun argument
nouveau. Suite entière du lot verte (88 378 attentes).

## Limites

- Un offset donné en vecteur entre dans tous les prédicteurs linéaires
  d'un `vglm()`, y compris celui de la dispersion d'un `negbinomial()` :
  c'est le comportement documenté de VGAM, pas le modèle d'exposition de
  `glm.nb()`. La variance est celle du modèle ajusté. La note dit
  « Offset » sans le préciser et la ligne de dispersion donne la valeur à
  offset nul : à reprendre.
- Les familles de la voie générique n'ont pas toutes un étalon externe :
  les garde-fous les protègent, pas une comparaison.
- Les écarts hors Windows ne sont connus que par la CI.
