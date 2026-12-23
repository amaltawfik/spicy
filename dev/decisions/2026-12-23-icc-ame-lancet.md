# ADR 2026-12-23 : ICC de glmmTMB, ligne de l'AME, intervalle du Lancet

**Statut** : l'ICC d'un `glmmTMB()` non gaussien est approuvé par Amal le
23.12. Le reste est décidé sous délégation.

## ICC

Un `glmmTMB()` binomial ou de Poisson à une constante aléatoire montre son
ICC, par la règle de `glmer()`. Mesuré sur le même modèle : 0,2270 des deux
côtés pour `MASS::bacteria`, 0,6971 pour `MASS::epil`.

Deux cas n'ont plus d'ICC. Le premier est un modèle dont le seul terme
aléatoire est une pente, `(0 + x | g)`. Le second est un ajustement à
inflation de zéros, gaussien compris. La 0.14.1 en montrait un dans les
deux cas.

## Ligne de l'AME d'un prédicteur transformé

Quand une variable n'entre dans le modèle que par un terme à un
coefficient, comme `log(x + 1)` ou `I(x^2)`, son AME se place sur la ligne
de ce terme. La note dit qu'il est par unité de la variable elle-même.
Seul `log(x)` était reconnu : le code cherchait « (x) » dans le nom du
terme.

## Intervalle du préréglage `lancet`

Dès qu'une borne d'une colonne est négative, la colonne entière écrit
« to » entre les bornes (« à » en français). Le tiret demi-cadratin butait
sur le signe moins : « [-6·49–-4·20] ».

Les consignes aux auteurs du Lancet ne donnent pas de règle. La décision
suit l'usage relevé : sur 40 articles en accès libre de 2024 à 2026, les
16 qui ont une borne négative écrivent tous « to », par exemple
PMC10865779, PMC12062190 et PMC12784215. Le troisième écrit « to » dans
toute la colonne, bornes positives comprises, d'où la règle par colonne.
Un `ci_sep` donné par l'utilisateur l'emporte.

## Test d'un terme sous une variance de grappes singulière

Avec trop peu de grappes pour tester un terme, la cellule reste vide et un
avertissement le dit. La 0.14.1 imprimait un khi-deux de 3,2e13 pour un
`lmer()` à deux grappes sous `partial_chi2`.
