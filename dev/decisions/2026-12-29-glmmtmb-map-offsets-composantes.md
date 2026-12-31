# ADR 2026-12-29 : glmmTMB avec `map`, offset d'une composante

**Statut** : décidé sous délégation du 28 au 30.12.

## Contexte

Deux écritures d'un même modèle donnaient deux tableaux.

- `map` de glmmTMB tient un paramètre à sa valeur de départ ou en lie
  plusieurs. Un coefficient tenu à 0,3 est le même modèle que
  `offset(0.3 * x)`. La 0.14.1 laissait les AME vides pour un ajustement à
  `map` sans effet aléatoire, et ses statistiques d'ajustement s'écartaient
  de celles du jumeau écrit avec un offset.
- Un offset peut entrer dans une autre partie du modèle que la moyenne : la
  partie zéro d'un `zeroinfl`, la précision d'un `betareg`, la dispersion
  d'un glmmTMB. La note du tableau nommait l'offset sans dire où il entre,
  et la ligne du paramètre dérivé (φ, θ) restait affichée alors qu'elle ne
  vaut que pour un offset de 0.

## Décision

`map` :

- Un coefficient tenu par `map` se traite comme un offset. Le tableau rend
  le même R², le même ICC, le même test du rapport de vraisemblance, le
  même AIC et les mêmes AME que le jumeau écrit avec `offset()`.
- AME : le moteur reçoit une vue de l'ajustement réduite aux coefficients
  estimés, et la valeur tenue entre dans la prédiction comme une constante.
  Erreurs types par la méthode delta sur la variance des paramètres
  estimés.
- Variance robuste : `"CR0"` et `"CR1"` par le sandwich de spicy pour un
  ajustement à `map` ou à coefficient aliasé. `glmmTMB::sandwich()` s'arrête
  sur ces ajustements.
- Test du rapport de vraisemblance des effets aléatoires : le modèle nul
  tient ce que `map` tient. Quand `map` tient l'écart type d'un effet
  aléatoire, ou quand `equalto()` le donne, aucun test n'est rendu : le
  modèle nul n'a plus cet effet, l'ajustement le garde quoi qu'il arrive, les
  deux ne sont pas emboîtés. Une corrélation tenue ou des paramètres liés
  gardent le test.
- R² de Nakagawa et ICC : la part tenue sort de la variance des effets
  fixes, comme celle d'un offset.
- AME par défaut (`ame_re = "marginal"`) : calculé quand `map` tient ou lie
  un paramètre de variance, et sous `propto()`. Une covariance donnée à
  `equalto()` est connue et tenue. Seul `mat()` reste refusé.
- Un AME où n'entre aucun paramètre estimé est une constante. Il s'affiche
  sans erreur type, sans test et sans intervalle, comme le coefficient tenu.
  Une variable tenue à 0 est dans ce cas sous tout lien, sauf si elle figure
  dans une autre partie de la moyenne ou porte une pente aléatoire.

Ordre des paramètres :

- La variance d'un ajustement est construite par position, dans l'ordre où
  TMB tient ses paramètres, avec des noms à nous (`theta_1`, `thetazi_1`,
  `psi_1`). Tous les lecteurs la prennent dans `.fit_vcov()`.
- `summary(fit)` n'est plus lu pour z, p et le nombre de groupes.
- Le nombre de paramètres de variance et de famille se lit dans `parList()`
  de TMB.

Coefficients standardisés :

- Un ajustement qui tient des valeurs dans l'unité de ses données
  (coefficient ou variance tenus par `map`, covariance connue, `sigma = 1`)
  n'est pas réajusté sur des données réduites. Le réajustement garderait ces
  valeurs telles quelles et rendrait les coefficients d'un autre modèle.
  L'ajustement est réexprimé sur le plan standardisé, sans seconde
  optimisation.
- Refus motivé quand le plan n'a pas de constante ou qu'il manque les effets
  principaux d'une interaction. Une transformation écrite dans la formule est
  refusée comme pour un ajustement libre.

Offset d'une composante :

- Une partie du modèle qui porte un offset est une partie modélisée. Elle
  s'affiche par son bloc, avec sa constante, et la ligne du paramètre
  dérivé disparaît.
- La note nomme l'offset et la composante où il entre. Une formule unique
  de `zeroinfl` ou de `hurdle` met l'offset dans les deux parties : la note
  le dit deux fois. L'argument `offset =` ne touche que la partie
  principale.
- Même règle pour un glmmTMB à `dispformula = ~ offset(z)`.
- Un modèle gaussien dont la dispersion est modélisée, donnée par un offset
  ou nulle (`dispformula = ~0`) n'a pas d'écart type résiduel unique. La
  ligne σ (Residual) et l'ICC demandent une dispersion constante. Sous
  `dispformula = ~0`, le modèle n'a pas de variance résiduelle : la ligne
  σ (Residual) n'est pas affichée (elle l'était à 0,00, sans erreur type).
- Pas de test du rapport de vraisemblance des effets aléatoires sous
  `dispformula = ~0` : le modèle nul n'aurait plus aucune variance.

Les R² de McFadden et de Nagelkerke d'un `vglm()` à données groupées se
calculent sur les essais, comme pour un `glm()`.

## Étalons

Rejoués par moi le 29.12 (`map_fitstats.R`) sur un ajustement à `map` et
son jumeau à `offset(0.3 * x2)` :

| Statistique | 0.14.1, `map` | 0.14.1, jumeau | Lot, `map` et jumeau |
|---|---|---|---|
| R² marginal | 0,4818 | 0,1546 | 0,1542 |
| R² conditionnel | 1,0000 | 0,3916 | 0,3908 |
| Test LR des effets aléatoires | 60,87 | absent de la note | 61,96 |
| Test LR, dispersion tenue (NB2) | 39,68 | sans objet | 46,29 |

Valeurs à la main des deux tests : 61,9635 et 46,2948. ICC 0,2797 et AIC
1034,29 des deux côtés sur le lot.

AME et erreurs types contre une méthode delta écrite à la main
(`replay27c.R`, rejoué sur l'arbre réuni, six ajustements à `map`) :

| Ajustement | AME de x1 | Erreur type | Écart relatif au calcul à la main |
|---|---|---|---|
| Poisson, b2 tenu à 0,3 | 0,529511 | 0,061936 | 2e-9 ; 3e-7 |
| Le même sous CR0 | 0,529511 | 0,094689 | 2e-9 ; 8e-8 |
| Poisson, b1 et b2 liés | 0,515198 | 0,049974 | 2e-9 ; 6e-7 |
| Poisson à constante aléatoire, b2 tenu, marginal | 0,464172 | 0,078873 | 2e-9 ; 2e-5 |
| NB2, dispersion tenue à 2, marginal | 0,673896 | 0,138862 | 2e-9 ; 3e-6 |
| Poisson à excès de zéros, constante de la partie zéro tenue | 0,533702 | 0,062511 | 3e-9 ; 8e-6 |

La 0.14.1 laissait la colonne en tirets pour les ajustements de Poisson sans
effet aléatoire. Avec une constante aléatoire elle donnait l'AME conditionnel
(0,469429 pour x1), égal à celui de `ame_re = "conditional"` d'aujourd'hui.

Trois défauts de la 0.14.1 mesurés sur les mêmes données :

- Étiquettes de `map` non triées, `factor(c("c", "a", "b"))` : erreurs types
  échangées entre les coefficients, une valeur p de 0,45 là où elle vaut
  0,00005. `vcov()` et `summary()` de glmmTMB 1.1.15.2 font le même échange.
- `sigma = 1` tenu, coefficients standardisés : z de 5,4 là où il vaut 22,8.
- `dispformula = ~0` : khi-deux du test des effets aléatoires supérieur à
  1e9.

L'AME marginal sous `propto()` est comparé à celui du jumeau `(1 | g)`.

## Pesée

609 lignes ajoutées et 160 retirées dans `R/` pour les deux lots (20
fichiers), 1 340 lignes de tests.
Les corrections du 30.12 (lecture par position, dispersion gaussienne,
coefficients standardisés par réexpression) ajoutent 377 lignes et en
retirent 179 dans `R/`, avec 572 lignes de tests.

1. Une vue de l'ajustement réduite aux paramètres estimés, lue par les routes
   existantes. Retenue : `map` n'a pas de route à lui.
2. Refuser tout ajustement à `map`. Écarté : le jumeau écrit avec `offset()`
   est accepté, et la 0.14.1 en montrait le tableau, avec un R² et un test
   faux.
3. Attendre les corrections de glmmTMB et de marginaleffects. Écarté : deux
   projets, sans date.

## Limites

- Un coefficient tenu s'affiche avec un tiret à la place de son erreur
  type, et un écart type tenu comme un écart type estimé. Aucune phrase de
  note ne dit que `map` les fixe : à proposer.
- La note d'un ajustement brms nomme l'offset de la moyenne. Ceux des parties
  zi, hu et phi n'y sont pas : ces parties n'ont pas de bloc dans le tableau.
- glmmTMB laisse de côté sans le dire l'offset de
  `ziformula = ~ 0 + offset(v)` et celui de la `dispformula` d'une loi de
  Poisson. La note ne les nomme pas.

## Amont

Trois candidats au registre local, sans brouillon : `glmmTMB::sandwich()`
s'arrête sur un ajustement à `map` (1.1.15.2), `vcov()` et `summary()`
échangent les erreurs types quand les étiquettes de `map` ne sont pas triées
et qu'aucune n'est liée, et les méthodes glmmTMB de marginaleffects écrivent
les coefficients par position, ce qui est faux avec `map`.
