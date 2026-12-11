# ADR 2026-12-10 — `table_regression_outcomes()` pour des modèles déjà ajustés

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est la seconde
moitié du point 17 de `dev/_source/2026-12-09/plan_0.15.md`, écartée le
21.11 pour sa taille et reprise dans la 0.15.

## Contexte

`table_regression_outcomes()` ajuste lui-même un modèle par outcome,
avec les mêmes covariables, et montre la ligne d'une exposition. Un
tableau d'outcomes réel mêle souvent des modèles qui ne se ressemblent
pas : une régression linéaire, une logistique, un Cox stratifié, un
modèle mixte. La fonction ne pouvait pas les recevoir.

## Décisions

1. **`outcomes` reçoit une liste nommée de modèles ajustés**, de toute
   classe que `table_regression()` accepte. Chaque ligne du tableau est
   la ligne de l'exposition dans son modèle, telle que
   `table_regression()` la donnerait pour ce modèle seul.
2. **La note dit de quoi chaque modèle est fait** : ses covariables
   (« Adjusted for … »), ses strates et ses fragilités (« stratified
   by … »), un lissage tel qu'il est écrit (`s(age)`). Une interaction
   entre covariables se lit dans l'objet `terms` du modèle (attributs
   `order` et `factors`) et s'écrit comme le tableau écrit une
   interaction, « sex × dose ». Une phrase propre à un modèle porte le
   libellé de son outcome.
3. **`exponentiate` prend une valeur par outcome**, par position ou par
   nom. `cluster` se résout modèle par modèle, dans les données de
   chacun.
4. **L'exposition est un terme à elle dans chaque modèle.** Une
   exposition prise dans une interaction, absente d'un modèle ou présente
   dans la seule partie zéro d'un modèle à inflation de zéros est
   refusée par une erreur classée qui nomme l'outcome.
5. **Refus.** Un `nls` (ses lignes sont des paramètres, pas des termes),
   une classe sans tableau, `model_labels` (les outcomes se nomment dans
   `outcomes`), `c()` à la place de `list()`. Une erreur d'évaluation
   d'un élément de la liste n'est jamais avalée : le refus nomme
   l'élément et garde la condition d'origine.
6. **Les phrases de la note sont des parts séparées.** Dans une pile de
   deux tableaux d'outcomes, la phrase commune s'imprime une fois et
   seule la phrase d'ajustement qui diffère prend le libellé de son
   panneau.

## Écarté

- Une interaction reconnue au deux-points du nom du terme : la première
  version le faisait. `factor(sex):dose` restait écrit tel quel et une
  variable nommée `` `a:b` `` aurait été coupée. L'arbre syntaxique du
  terme ne sert plus que de garde, pour un objet `terms` sans ses
  attributs. Aucune classe testée n'y tombe.
- `model_labels` gardé pour renommer une colonne : il n'a pas de sens
  dans un tableau dont les lignes sont les outcomes.

## Taille

| Partie | Estimation du plan | Mesuré |
|---|---|---|
| Première version | | `R/` +1 147/−41, tests +931/−3 |
| Corrections de l'audit | | `R/` +327/−10, tests +358/−1 |
| Suite (interactions, parts de note) | | `R/` +103/−43, tests +98 |
| Total | 300 à 500 lignes | `R/` +1 577/−94 |

L'estimation comptait la lecture de la ligne d'exposition. Le reste
vient de ce qu'un modèle ajusté par l'utilisateur peut être n'importe
quoi : quinze classes à lire, des données propres à chaque modèle pour
`cluster`, une note qui décrit des modèles différents et un refus par
façon de se tromper.

## Vérification

Par l'agent : ses fichiers sous `CI=true`, le balayage des refus sous CI
puis hors CI.

Audit indépendant (un agent qui n'avait pas écrit le code, arbre
`d4559e79` contre `8aec047b`). Les nombres sont justes : chaque ligne
égale celle de `table_regression()` du modèle seul pour quinze classes
(écart 0), les colonnes ajustées égalent `p.adjust()`, et 35 appels de
la forme qui ajuste, de `table_regression()`, de `table_regression_uv()`
et de `table_stack()` sont identiques à la référence. Huit points
autour, tous corrigés : `cluster` inutilisable dans la forme nouvelle,
erreurs d'évaluation avalées, `exposure` omis, refus d'un `nls` pour une
raison fausse, `model_labels`, six messages, trois phrases de la note,
la phrase GEE sans libellé. Deux étalons de tests étaient circulaires ou
trop larges, remplacés par des étalons indépendants.

Par moi : diff de `R/` relu, passe sur l'arbre repris par-dessus le main
de 17 fichiers sous CI et de quatre hors CI (11 645 attentes), sans
échec ni erreur, aucun cliché nouveau. Entré sur le main local le 11.12
vers 0 h 30. La relecture a relevé la détection au deux-points
(décision 2), et le lot de la casse la phrase d'ajustement sans libellé
dans une pile (décision 6). Les deux sont corrigés par la suite :
six fichiers verts chez l'agent, puis quatre sur l'arbre repris
par-dessus le lot 14 (2 414 attentes, aucun échec ni erreur, aucun
cliché nouveau). Entrée sur le main local le 11.12 à 1 h 16.

Non vérifié : l'omission de `p` par défaut pour un modèle bayésien n'est
testée que sur un objet factice, la chaîne Stan de la machine étant en
panne. Aucun rendu regardé à l'image.

Commits : `467160fd`, `404daf82`, `b07dcbaf`, `db13df1f`, puis la suite
`8a55fbac`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
