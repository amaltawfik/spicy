# ADR 2026-12-10 — `table_stack()` pour les tableaux descriptifs

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est le point
24 de `dev/_source/2026-12-09/plan_0.15.md`.

## Contexte

`table_stack()` empilait des tableaux de régression et refusait un
tableau descriptif. Un « Tableau 1 » mêle pourtant des variables
catégorielles et continues, que `table_categorical()` et
`table_continuous()` rendent dans deux tableaux séparés, chacun avec sa
note.

## Décisions

1. **Quatre familles** : `table_categorical()`, `table_continuous()` et
   leurs jumelles d'enquête. Une pile ne mêle pas tableaux descriptifs
   et tableaux de régression : refus classé `spicy_stack_mismatch`.
2. **Chaque famille enregistre les parties de sa note**, comme la
   régression le fait. Aucune sortie existante ne change : un test
   recompose la note à partir des parties et la compare à la note du
   tableau seul. Ce contrôle vit dans les tests, pas à l'exécution.
3. **Note fusionnée.** Une phrase que tous les panneaux portent
   s'imprime une fois. Les autres gardent le libellé de leur panneau.
4. **Valeurs p.** Elles restent ajustées dans chaque panneau, et la note
   le dit une fois quand tous les panneaux ont la même méthode
   (clés `note_p_adjusted_per_panel*`). Un panneau qui ajuste seul écrit
   sa phrase sous son libellé.
5. **En-têtes.** Des panneaux dont le `by`, les colonnes ou les niveaux
   diffèrent ouvrent leur propre rangée d'en-tête.
6. **Excel et presse-papiers** écrivent les cellules que chaque tableau
   écrit seul : bornes de l'intervalle en deux colonnes, formats et
   alignement de la famille. Une cellule sans nombre prend le format
   General, sauf dans les colonnes n et % de `table_categorical()`.
7. **La colonne « Group »** des panneaux continus est alignée à gauche
   dans chaque moteur et en console.
8. Un data frame passé à la pile est refusé par « not a spicy table ».

## Écarté pour l'instant

`table_outcome()`, `table_battery()`, `table_multiresponse()` et leurs
jumelles. Il leur faut l'enregistrement des parties de note, une
branche dans `.stack_desc_spec()` et `.stack_desc_long()`, et une règle
Excel par famille. À ouvrir si quelqu'un le demande.

La casse après un libellé de panneau (« Categorical: P-values… ») est
laissée au lot transversal (points ouverts, C.27).

## Taille

| Partie | Estimation du plan | Mesuré |
|---|---|---|
| Parties de note des familles | | `R/` +916/−133, dont `R/stack_descriptive.R` (711 lignes) |
| Pile | | `R/` +182/−30 |
| Total | 500 à 900 lignes | `R/` +1 098/−163, tests 1 000 lignes |

## Vérification

Par l'agent : 33 fichiers de tests sous `CI=true` et les trois fichiers
de rendu hors CI, sans échec après corrections. Le premier passage du
fichier nouveau a montré deux défauts du code du lot, corrigés avant le
commit. Les formats et l'alignement des cellules Excel différaient du
tableau seul, alors que le rapport d'écriture les disait identiques : la
sonde qui le vérifiait était cassée. `tidy()` et `glance()` d'une table
en `layout = "stacked"` échouaient. Le test Excel compare maintenant
valeurs, types, formats et alignement sur six panneaux.

Exemple de l'aide : 0,68 s en médiane de trois mesures, laissé hors de
`\donttest{}`.

Par moi : reprise des deux commits par-dessus le lot 16, avec quatre
conflits où les deux côtés se gardent (clés i18n voisines, cliché des
clés, rôle `"added"` dans `R/table_stack.R`). Formatage, liens roxygen
et sentinelle ASCII propres, `document()` sans changement. Passe sur
l'arbre fusionné, un processus R par fichier sous `CI=true` : sept
fichiers (`table_stack_descriptive`, `i18n`, `add_rows`,
`fit_stats_layout_note`, `engine_parity_xlsx`, `table_stack`,
`i18n_language`), 3 662 attentes, aucun échec ni erreur, aucun cliché
nouveau.

Non vérifié : aucun rendu regardé à l'image (Word et Excel contrôlés au
contenu), aucune suite complète.

Commits : `321a4b56`, `02d499e3`, entrés sur le main local le 10.12 à
14 h 37 par avance rapide, non poussés.

## Audit indépendant et corrections (10.12, soir)

Un agent qui n'avait pas écrit le code a exécuté la pile descriptive sur
`02d499e3` contre `8f5ac67c`. Aucun nombre faux, ni dans les cellules ni
dans les notes fusionnées : 26 appels identiques avant et après le lot,
cellules des panneaux égales à celles du tableau seul dans tinytable, gt
et flextable. Huit points autour, corrigés par `c5e4674b` (`R/`
+124/−18, tests +202) :

1. Un tableau descriptif dont les lignes ont changé après sa
   construction est refusé comme un tableau de régression
   (`spicy_invalid_input`). Avant, les lignes retirées revenaient en
   silence. Les colonnes ne sont pas contrôlées, la régression ne le
   fait pas non plus.
2. En console, sous un style qui porte les effectifs en en-tête (jama,
   lancet), les en-têtes de groupe d'une pile s'impriment entiers.
3. La feuille Excel d'une pile descriptive s'appelle « Descriptives »
   (clé existante `excel_sheet_continuous`).
4. Les refus nomment ce qu'ils refusent : un résultat de `freq()`, de
   `cross_tab()` ou de `code_book()`, un panneau `NULL`.
5. Un libellé de panneau qui finit par un deux-points le perd dans la
   note (« Smoking: … » au lieu de « Smoking:: … »).
6. Trois phrases de l'aide corrigées, neuf blocs de tests ajoutés.

Vérification des corrections. Par l'agent : dix fichiers sous CI et le
balayage des refus hors CI, sans échec, aucun cliché changé. Par moi :
diff de `R/` relu, reprise par-dessus `60856328` (lots 13 étape 1 et
14) sans conflit, passe sur l'arbre repris de huit fichiers sous CI
(2 997 attentes) et de `refusal_messages` hors CI (172), aucun échec ni
erreur, aucun cliché nouveau. Entré sur le main local le 10.12 à
22 h 49.

Laissés aux points ouverts (C.31, C.32) : sous jama, une pile mixte
répète les effectifs de groupe, en en-tête du panneau catégoriel et
dans la note du panneau continu. À faible largeur, la coupe horizontale
peut séparer « LL » et « UL » sous « 95% CI ».

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
