# ADR 2026-12-05 : la ligne de la constante ne s'affiche que si elle a une valeur

**Statut** : mis en œuvre le 2026-12-05, branche `lot-blank-rows`. Décidé sous délégation, à rapporter à Amal.

## Contexte

Un tableau de colonnes d'AME seules imprimait une ligne `(Intercept)` dont toutes les cellules étaient vides : une constante n'a pas d'effet marginal. Le défaut existait dans la 0.14.1. Trois articles le contournaient par `show_intercept = FALSE`.

## Décisions

1. **La règle.** Au rendu, la ligne d'une constante s'affiche si au moins une colonne affichée a une valeur pour elle dans au moins un modèle.

2. **Elle vaut aussi pour `show_intercept = TRUE` écrit dans l'appel.** Personne ne demande une ligne vide. `intercept_position = "last"` ne déclenche alors aucun avertissement.

3. **Affichage seulement.** `tidy()` et `output = "long"` gardent la ligne B de la constante. Aucune valeur calculée ne change.

4. **Un tableau que la règle viderait garde sa ligne.**

5. **La règle ne s'étend pas aux autres lignes.** Les blocs (seuils, effets aléatoires, composantes, termes lisses) sont déjà retirés quand ni `b` ni `beta` n'est affiché. Les lignes de référence et les en-têtes de facteur sont vides ou à tiret par construction. La constante était le seul cas constaté, et une règle générale n'aurait servi aucun cas vu.

6. **Même principe pour une phrase de la note.** La phrase sur l'exponentiation ne sort que si le tableau affiche `b`, `se` ou `ci`, les colonnes dont `build_exp_intercept_footer_block_from_frames()` dépendait déjà.

## Mise en œuvre

`render_regression_table()` (`R/regression_render.R`) fabrique la ligne de chaque constante avant la boucle des lignes. Si toutes ses cellules sont vides, il la retire de `coefs` et de `aligned$coefs_aligned`, que tous les moteurs lisent (console, tinytable, gt, flextable, Excel). Une fermeture locale `body_row()` porte l'unique appel à `build_body_row()`, pour la passe et pour la boucle.

Taille : 43 lignes ajoutées et 19 retirées dans `R/regression_render.R`, 3 lignes dans `R/regression_titlefooter.R`, l'aide de `show_intercept`.

## Ce qui est établi

Par exécution, sur la branche du lot :

- Un `glm` et un `lm` sous colonnes d'AME seules n'ont plus la ligne. `c("b", "ame")` la garde.
- Il en va de même pour deux modèles côte à côte, pour `intercept_position = "last"`, pour `table_regression_uv(show_intercept = TRUE)`, pour `table_stack()` et pour tinytable.
- `n_events` seul garde la ligne, la constante y ayant une valeur. `partial_eta2` seul la retire sans toucher aux niveaux d'un facteur.
- 33 fichiers de tests du rendu relancés sans échec ni erreur. Aucun cliché n'a bougé.

Par lecture : la seule note qui nomme la ligne de la constante (`note_exp_intercept`) dépend des colonnes `b`, `se` et `ci`. Elle ne peut pas sortir quand la ligne a disparu.

## Gardes

`tests/testthat/test-blank_intercept_row.R` (dix tests) et `tests/testthat/test-exponentiate-classes.R` (la phrase de la note).
