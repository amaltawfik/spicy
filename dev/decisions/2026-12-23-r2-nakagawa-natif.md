# ADR 2026-12-23 : le R² de Nakagawa calculé par spicy

**Statut** : décidé sous délégation, après le point 4 de la liste du 23.12
(R² et ICC d'un modèle mixte pondéré). Remplace le partage décrit dans
l'ADR du 2026-11-13 (`2026-11-13-nakagawa-r2-beta-families.md`) : spicy
calculait les familles gaussienne, binomiale et Poisson et laissait les
autres à `performance::r2_nakagawa()`.

## Contexte

Le point 4 demandait de pondérer le R². En comparant les valeurs de
performance aux formules de l'article (Nakagawa, Johnson et Schielzeth
2017), aux deux moteurs lme4 et glmmTMB et aux lignes répétées, plusieurs
nombres publiés par la 0.14.1 se sont révélés faux, dans le code de spicy
comme dans celui de performance (0.20.0, avec insight 1.8.0). Corriger la
seule voie pondérée les aurait laissés en place.

## Décision

Un seul calcul, dans `R/regression_frame.R`, pour toutes les familles :

- partie fixe : variance de Xb sans le décalage ;
- partie aléatoire : pour chaque terme, moyenne sur les lignes de z W z',
  lue par position dans la matrice Z de l'ajustement (Johnson 2014 pour
  les pentes). La formule n'est plus relue : un groupe emboîté, deux
  termes sur un même facteur ou une structure `ar1()` comptent ;
- un terme à un niveau par ligne est de la surdispersion : dans le
  dénominateur seulement (Nakagawa et al. 2017, p. 3) ;
- distribution : σ² pour le lien identité, variance latente du lien pour
  le binomial, ln(1 + Var(y) / E(y)²) pour le lien log, à la moyenne du
  modèle nul exp(b0 + V / 2) où V est la variance aléatoire totale
  (éq. 5.8) ;
- R² vide quand la famille n'a pas de variance établie sur l'échelle du
  lien. L'ICC de `glmer()` suit la même règle.

Le fichier perd 420 lignes, et performance ne sert plus qu'aux
tests.

## Ce qui était faux

| Modèle | 0.14.1 | Maintenant | Cause |
|---|---|---|---|
| `glmmTMB()`, `(1 \| g/b)` gaussien | 0,078 | 0,615 | variance des termes perdue ; `lmer()` donnait 0,615 |
| Poisson, effet par ligne | 0,737 (glmer), 0,391 (glmmTMB) | 0,407 | effet compté comme expliqué, ou deux façons de le lire |
| Poisson, pente aléatoire, x puis x + 5 | 0,51 puis 0,78 | 0,53 | moyenne du modèle nul prise à x = 0 |
| famille t, y puis 10 y | 0,392 puis 0,866 | 0,279 | σ au lieu de la variance σ²ν / (ν − 2) |
| `nbinom1()` | 0,310 | 0,199 | φ lu comme θ |
| `ziGamma()` avec zéros | 0,177 | 0,061 | zéros laissés de côté |
| `gaussian("log")`, y puis 10 y | 0,020 puis 0,0002 | vide | σ² sur l'échelle de la réponse |

Valeurs du R² conditionnel, sur des données simulées, calculées le 23.12
avec les deux versions.

## Preuve

- Effets aléatoires sur la constante : écart d'au plus 1e-14 avec
  performance pour les familles que les deux calculent de la même façon
  (gaussienne, normale asymétrique, binomiale, Poisson,
  `nbinom2`, `genpois`, `compois`, Gamma, Tweedie, lognormale, et les
  versions tronquées ou à zéros en excès de Poisson et de la binomiale
  négative).
- `tests/testthat/test-nakagawa_r2_families.R` : valeurs attendues écrites
  depuis l'article et les paramètres de l'ajustement, les deux moments
  étant sommés sur la fonction de probabilité. Aucune ne vient d'un autre
  package.
- Même valeur dans lme4 et glmmTMB, et dans les lignes répétées, pour les
  structures `g/b`, `||`, `us()`, `diag()` et `ar1()`.

## Laissé vide

- Beta, beta ordonnée, bêta-binomiale, binomiale de Conway-Maxwell,
  binomiale à zéros en excès, gaussienne inverse, et tout lien autre que
  ceux de l'article.
- `dispformula` avec covariables : une variance par ligne.
- `glmer()` pondéré d'une famille à échelle (Gamma) : σ change avec
  l'échelle des poids.

## Trouvé en route et corrigé

Les degrés de liberté du test de la partie aléatoire comptent les
paramètres de la structure (2 au lieu de 3 pour `diag()`, 2 au lieu de 15
pour `ar1()` sur cinq temps). Les deux termes de `(x || g)` portent le
même nom de groupe. `re_test = "lrt"` laisse les p vides, avec un
avertissement, pour une autre structure que `(x | g)`.
