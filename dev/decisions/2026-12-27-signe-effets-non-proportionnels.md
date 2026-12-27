# ADR 2026-12-27 : signe des effets non proportionnels d'un `clm()`

**Statut** : validé par Amal le 27.12.

## Contexte

`ordinal::clm(y ~ x, nominal = ~u)` ajuste
`link(P(Y <= j)) = theta_j + tau_j u - beta x`. Le coefficient commun
`beta` entre avec un signe moins : positif, il rend les catégories
supérieures plus probables. Les effets `tau_j` de `nominal` déplacent les
seuils et entrent avec un signe plus : positifs, ils rendent les catégories
inférieures plus probables. `summary()` et `coef()` donnent `tau_j`, et le
tableau faisait de même depuis la 0.14.1. Deux lignes voisines de même
signe s'y lisaient donc en sens contraires, et la colonne des rapports de
cotes mêlait des rapports sur Y > j et sur Y <= j. Une note ajoutée le
26.12 le signalait sans le corriger.

## Décision

Les lignes du bloc « Non-proportional effects » donnent
`gamma_j = -tau_j`. L'estimation et la statistique changent de signe, les
bornes de l'intervalle changent de signe et s'échangent, l'erreur type et
la valeur p restent. Sous `exponentiate`, le rapport de cotes est l'inverse
de celui de la 0.14.1. Les seuils, les effets d'échelle, les effets
marginaux et les tableaux d'un `vglm()` ne changent pas.

La règle vaut pour toutes les lignes du bloc. Sous
`threshold = "symmetric"`, `"symmetric2"` ou `"equidistant"`, une ligne
porte sur un paramètre de seuil (`central.k`, `threshold.1`, `spacing`) et
donne aussi l'opposé de `coef()`.

La note dit le sens de lecture. Avec des seuils libres, un effet positif
rend les catégories supérieures plus probables. Avec des seuils structurés,
il abaisse un seuil ou réduit un espacement.

## Fondement

Agresti (2010), section 3.6.4, p. 77-78, écrit le modèle à cotes
partiellement proportionnelles avec les deux jeux d'effets dans le même
prédicteur linéaire et sous le même signe, équation (3.15) :
« logit[P(Y <= j)] = alpha_j + beta'x + gamma_j'u ». Passage lu dans
l'ouvrage. Il renvoie à Peterson et Harrell (1990), que nous n'avons pas
relu.

`VGAM::vglm(cumulative(parallel = FALSE ~ u))` suit la même écriture : un
seul signe pour tous les coefficients, celui de `reverse`.

## Pesée

- Garder `tau_j` et la note. Le tableau se compare ligne à ligne à
  `summary()`, mais il garde deux sens de lecture, que seule la note
  sépare.
- Inverser. Un seul sens de lecture, celui de la littérature. Une ligne ne
  se compare plus à `summary()` qu'au signe près, ce que disent l'aide et
  la note.
- Seuils structurés : une règle par type de paramètre aurait laissé
  `spacing` au signe de `coef()`. Écarté : une seule règle se documente en
  une phrase, et la note dit ce que fait un effet positif.
- Taille : 11 lignes nettes de `R/` hors aide.
- Le changement se voit par rapport à la 0.14.1 : entrée « Breaking
  changes » de NEWS.

## Vérification

Exécuté le 27.12.

- Six ajustements (`wine` et des données simulées, n = 1500, liens logit,
  probit et log-log complémentaire) : chaque ligne égale l'opposé du
  coefficient de `vglm(cumulative(parallel = FALSE ~ u))` à 3,4e-7 près, et
  l'opposé de `coef()` avec les bornes échangées, sans écart.
- Rejoué à part sur `wine` : les quatre lignes (1,6151 ; 1,5116 ; 1,6748 ;
  1,0506) égalent les coefficients de `vglm(cumulative(reverse = TRUE))` et
  les log-rapports de cotes de Y > j tirés de `predict()` du `clm`.
- Effets marginaux identiques avant et après.
- Seuils structurés (`symmetric`, `symmetric2`, `equidistant`, sur `wine`
  et sur des données simulées) : les seuils par niveau de la variable
  nominale, reconstruits depuis les paramètres, montrent qu'une ligne
  positive sur `central.k` ou `threshold.1` abaisse les seuils qui en
  dépendent et qu'une ligne positive sur `spacing` réduit l'espacement
  qu'elle paramètre.

Les erreurs types d'un `clm` et d'un `vglm` diffèrent de 2,8 % au plus sur
ces ajustements : le premier inverse l'information observée, le second
l'information attendue.

## Limites

- `exponentiate` reste refusé pour un `clm` à lien log-log complémentaire
  qui a des termes `nominal`.
- Les chaînes françaises de la note restent à relire.

## Références

- Agresti, A. (2010). *Analysis of Ordinal Categorical Data* (2e éd.).
  Wiley.
- Peterson, B. et Harrell, F. E. (1990). Partial proportional odds models
  for ordinal response variables. *Applied Statistics*, 39(2), 205-217.
