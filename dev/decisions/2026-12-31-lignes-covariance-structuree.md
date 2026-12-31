# ADR 2026-12-31 : une ligne par paramètre de la covariance des effets aléatoires

**Statut** : décidé sous délégation (lot 38, commits `740ac596` à `abc0f4e9`).
Corrige des défauts publiés par la 0.14.1.

## Contexte

Un terme `ar1(0 + ft | g)` sur dix temps a deux paramètres, un écart type et
une corrélation. La 0.14.1 affichait dix écarts types identiques, une erreur
type sur deux d'entre eux et aucune corrélation. Les lignes d'un bloc se
lisaient dans `confint()` de glmmTMB, par le nom de l'effet.

Trois défauts venaient de cette lecture :

- Dans un bloc de trois effets ou plus, une corrélation dépend de plusieurs
  paramètres et `confint()` les déplace tous à la fois. L'erreur type et
  l'intervalle affichés étaient faux. Sur un bloc de cinq effets, deux
  intervalles sur dix excluaient 0 à tort : pour ρ = 0,26, [0,01 ; 0,56] au
  lieu de [−0,17 ; 0,58], et une erreur type de 0,14 quand `lmer()` donne 0,20
  sur le même modèle.
- Un nom d'effet qui contient `^`, `+` ou une virgule (`I(x^2)`, une modalité
  « 65+ », « Bern, city ») laissait les cases vides.
- Un terme voisin d'un bloc structuré perdait son erreur type.

## Décision

- Les lignes d'un bloc structuré sont ses paramètres, et la note nomme la
  structure. Une structure inconnue garde ses écarts types sans erreur type,
  et la note la nomme.
- Chaque ligne d'un bloc glmmTMB se lit dans `.fit_vcov(fit)` par position,
  par la méthode delta. Plus aucun motif n'est bâti sur un nom.
- Un paramètre tenu par `map` n'a pas d'erreur type et compte comme une
  constante pour les lignes qui en dépendent. Une corrélation tenue a sa ligne,
  sans erreur type, comme un écart type tenu.
- `ou()` montre la portée, inverse du taux de glmmTMB. `rr()` n'a que ses
  écarts types, `propto()` un seul, `equalto()` aucune ligne.
- `glmmTMBControl(full_cor = FALSE)` est refusé avec sa raison : l'ajustement
  ne garde pas la covariance de ses effets aléatoires.
- `dispformula = ~0` : ni ligne résiduelle ni test LR des effets aléatoires.
- L'intervalle d'une corrélation d'un bloc non structuré se construit sur
  atanh ρ pour glmmTMB comme pour `lmer()` et `lme()` (lot 44). Le paramètre propre d'une structure garde l'échelle sur laquelle
  le moteur l'estime, qui respecte son domaine.

## Étalons

- La hessienne de la vraisemblance dérivée par numDeriv : écarts de 2e-11 à
  1e-9 sur trois effets en ML, en REML, avec poids, `ziformula` et
  `dispformula`, et 2e-11 sur cinq effets.
- Le tableau du même modèle ajusté par `lmer()` : écart de 5e-5 au plus sur
  les erreurs types des corrélations à cinq effets.
- Quatre effets : avec les paramètres lus par colonnes au lieu de lignes, une
  corrélation de 0,19 devient 0,73. Le test le verrait.
- Deux effets : écart nul avec `confint()` sur l'erreur type.
- Écarts types du bloc non structuré et des quinze structures : 8e-16 au plus
  avec l'ancien code et avec `confint()`, `rr()` excepté.

## Pesée

1. Les paramètres de la structure. Retenu.
2. La matrice impliquée par la structure. Écarté : 45 corrélations tirées d'un
   seul paramètre pour un `ar1()` sur dix temps.
3. Les paramètres sur l'échelle de glmmTMB. Écarté : illisibles.

Coût : un fichier commun aux deux moteurs, `R/regression_re_structure.R`
(289 lignes). `R/` +558 sur l'ensemble du lot, tests +1 242.

## Limites

- `rr()` n'a pas de ligne pour ses charges.
- nlme garde ses lignes par paire.
- Une structure à venir demande une entrée dans `.re_block_rows()` et dans
  `.re_structure_text()`.
- `confint()` reste appelé pour le résidu (`.glmmTMB_sigma_ci()`) : l'échelle
  de ce paramètre a changé avec glmmTMB 1.1.9 et DESCRIPTION accepte 1.1.7.
- `(poly(x, 2) | g)` se lit « σ g 1 » et « σ g 2 », les noms que glmmTMB donne
  à ces colonnes (lot 44).

## Références

`?confint.glmmTMB` : « For random-effects terms with more than two elements,
the mapping is more complicated ». La limite sur les corrélations n'est pas
documentée dans les sources, l'aide, les vignettes ni les nouvelles de
glmmTMB 1.1.15.2 (recherche par grep).

Avenant à `2026-11-19-re-se-delta.md`, à la place de la limite sur les blocs de
trois termes : une corrélation glmmTMB a l'erreur type de la méthode delta
quelle que soit la taille du bloc, lue dans la variance des paramètres.
`confint()` déplace tous les paramètres à la fois : juste pour une ligne qui
dépend d'un seul, faux au-delà.
