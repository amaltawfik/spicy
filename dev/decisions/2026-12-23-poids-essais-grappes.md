# ADR 2026-12-23 : poids, essais et grappes, les autres points de la liste

**Statut** : points 1 et 3 à 9 de la liste du 23.12, approuvés par Amal.
Chaque valeur citée a été calculée le 23.12.

## 1. `cluster = ~a + b` est refusé

spicy lisait `~a + b` comme les cellules des deux variables. sandwich et
fixest lisent la même formule comme deux regroupements croisés
(Cameron, Gelbach et Miller 2011). Le message donne l'écriture des
cellules, `~a:b`, et dit que le regroupement croisé n'est pas calculé ici.
Une formule d'un seul terme qui ne nomme pas de variable (`~I(a > 4)`,
`~a | b`, `~1`) est refusée aussi : `~I(a > 4)` donnait deux grappes sans
le dire.
Un ajustement fixest à deux regroupements garde sa variance si `vcov` reste
à sa valeur par défaut. Contrôle : `~r:smoke` égale
`interaction(r, smoke)`.

## 3. Les essais d'un ajustement bayésien groupé

Les essais (`trials()` de brms, réponse à deux colonnes de rstanarm)
comptent dans les coefficients standardisés et dans l'AME, comme dans
`glm()`. Deux défauts trouvés en l'écrivant sont corrigés avec :

- l'AME d'un brms avec `trials()` était en nombre de succès, parce que
  `posterior_epred()` rend n p. Exemple à douze lignes et 221 essais : 0,148
  par année d'âge, contre 0,008 pour les mêmes données en lignes 0/1. La
  pente moyenne est maintenant divisée par le nombre moyen d'essais, ce qui
  donne exactement la moyenne des pentes de p pondérée par les essais ;
- le R² bayésien des deux packages porte sur n p, dont la variance contient
  celle de n. L'exemple donnait 0,81 (brms) et 0,67 (rstanarm). spicy le
  calcule sur les essais 0/1, 0,12, la valeur de `bayes_R2()` pour
  l'ajustement non groupé aux tirages près.

Les poids de vraisemblance de brms (`weights()`) pondèrent aussi l'AME, ce
que la documentation disait déjà.

## 4. R² de Nakagawa et ICC d'un modèle mixte pondéré

La variance résiduelle de la ligne i d'un `lmer()` pondéré est σ²/wᵢ. σ²
seul est celle d'une ligne de poids 1 et change avec l'échelle des poids :
R² marginal de 0,18 puis 0,03 quand tous les poids sont multipliés par 10,
pour le même modèle. spicy prend la moyenne pondérée de σ²/wᵢ, soit σ² sur
le poids moyen, et pondère la variance de la partie fixe. Le R² ne dépend
plus de l'échelle, égale celui du modèle jumeau
`lme(weights = varFixed())` et s'approche du R² du `lm()` pondéré. L'ICC
suit la même règle. performance garde σ². Pour Poisson, binomial négatif et les familles de glmmTMB, les
poids sont des effectifs, et le R² égale celui des lignes répétées. Un
`glmer()` Gamma pondéré ne montre pas de R² : aucune des deux lectures ne
se vérifie.

Le calcul entier est décrit dans `2026-12-23-r2-nakagawa-natif.md`.

## 5. McFadden d'un `feglm()` à famille continue

Même règle que `glm()` : la valeur change avec l'unité de la réponse. Le R²
de la déviance du `glm()` équivalent prend sa place (égal à celui de
`glm()` avec poids et décalage). Le remplacement par ce R² va un peu plus
loin que le point approuvé, qui demandait de retirer McFadden.

## 6 à 9

- La note de `vcov = "CR1S"` ne nomme plus Stata. L'équivalence avec
  `vce(cluster)` reste dans l'aide.
- `sigma` d'un `lm()` pondéré reste celui de `summary()`, et l'aide dit
  qu'il dépend de l'échelle des poids.
- Le R² de Cox et Snell d'un `coxph()` était calculé sans être affiché
  nulle part : retiré.
- L'aide donne le sens des poids par classe : précision pour `lm()`,
  `lmer()` et les `glm()` à dispersion estimée, essais pour un binomial,
  effectifs pour Poisson, `glm.nb()`, `polr()`, `clm()` et `multinom()`.
  Contrôle : les erreurs types pondérées de ces cinq dernières égalent
  celles des lignes répétées (écart d'au plus 4e-13).

## Trouvé en route et corrigé

- `polr()`, `clm()` et `clmm()` ajustés avec `model = FALSE` sont refusés.
  Les lignes d'AME d'un facteur portaient son nom sans niveau, et le
  modèle nul du pseudo-R² était ajusté sur des données relues. Seul le
  `polr()` sans `Hess = TRUE` l'était jusqu'ici.
- `ame_type = "sd"` : l'écart-type d'un ajustement groupé à nombre d'essais
  constant se prend sur les essais, comme quand ce nombre varie.
- Les messages sur un levier de 1 nomment les lignes concernées.
- `vcov = "HC0"` et `"HC1"` avec un levier de 1 : l'avertissement brut de
  sandwich est remplacé par une phrase de spicy, qui dit que l'erreur type
  du terme concerné est trop petite.
- L'avertissement de data.table sur une réponse en colonne matrice
  n'arrive plus à l'utilisateur.
- `tidy()` garde une ligne qui a un test sans estimation (partie non
  linéaire d'un `pspline()`).

## Mesuré et laissé

L'erreur type d'une AME calculée par `marginaleffects::avg_slopes()` pour
`lme()`, `lmer()` et `gls()` s'écarte de celle du coefficient de 4e-6 à
3e-4 en valeur relative, parce que son jacobien est numérique. `lm()` et
`glm()` suivent une forme close (écart d'au plus 2e-9). Un pas plus grand
(`numderiv`) ramènerait l'écart à 1e-8 pour les modèles linéaires.
L'écart ne se voit pas à deux décimales, et le changement toucherait les
tests qui comparent spicy à marginaleffects sur une dizaine de classes :
laissé tel quel.
