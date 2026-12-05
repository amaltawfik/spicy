# ADR 2026-12-05 : `table_outcome_svy()`

**Statut** : mis en œuvre le 2026-12-05, branche `lot-outcome-svy`. L'idée vient de la veille de gtsummary 2.7.0 (`tbl_svycontinuous()`) et a été validée par Amal le même jour. La signature et les conventions de détail ont été arrêtées sous délégation, toutes par le précédent de la famille.

## Contexte

`table_outcome()` décrit une issue continue selon plusieurs variables de groupement, un bloc de lignes par variable. Elle accepte des poids, pas un plan de sondage : avec des strates ou des grappes, ses erreurs standard, ses intervalles et ses tests sont faux. Les trois autres tableaux descriptifs avaient déjà leur jumelle sous plan (`table_continuous_svy()`, `table_categorical_svy()`, `table_battery_svy()`).

## Décisions

1. **Une jumelle, pas un argument.** `table_outcome_svy(design, outcome, select)` prend le plan en premier argument, comme les trois autres jumelles. `table_outcome()` renvoie vers elle quand elle reçoit un plan. Palier Experimental, depuis 0.15.0.

2. **Tous les nombres viennent de survey.** La ligne `Overall` est celle de `table_continuous_svy(select = )`. Chaque niveau est le domaine que découpe `table_continuous_svy(by = )`, avec les degrés de liberté des unités primaires qu'il retient, et la note en donne l'étendue. Le `n` affiché est l'effectif observé.

3. **Un test par bloc, celui de la famille.** `svyttest()` pour deux niveaux, le F de Wald de `regTermTest()` pour trois et plus, `svyranktest()` sous `test = "nonparametric"`. `test = "student"` avertit et rend le test par défaut, comme dans `table_continuous_svy()`. Les p des blocs s'ajustent par `p_adjust`.

4. **Quartiles en `qrule = "math"` par défaut**, comme `table_continuous_svy()`. Deux jumelles de la même famille ne rendent pas deux médianes pour le même plan. `"school"` et `"spicy"` restent offerts et la note nomme la règle.

5. **`drop_na = FALSE` par défaut**, comme `table_outcome()` : les valeurs manquantes d'une variable de groupement forment un domaine « (Missing) ».

6. **Un niveau déclaré et vide garde sa ligne**, avec n = 0 et des tirets, sans appel à survey : la règle de `table_outcome()`, pas celle de `table_continuous_svy(by = )`, qui retire ces niveaux. Un niveau où l'issue n'a aucune donnée affiche un tiret et la note le nomme.

7. **Hors de cette version** : les tailles d'effet et l'intervalle de la médiane. Il n'y a pas d'argument `by`.

## Code partagé

`.svy_group_test()` reçoit un argument `block` et `.outcome_note()` un argument `svy`. Les méthodes `print()`, `as.data.frame()`, `as_tibble()`, `tidy()` et `glance()` de `table_outcome()` servent les deux classes. Aucune sortie de `table_outcome()` ne change : ses fichiers de tests passent tels quels et aucun de ses clichés n'a été accepté de nouveau.

## Étalons

- survey 4.5, plan en grappes des données `api` : moyennes, erreurs standard, intervalles et écarts-types épinglés à 17 chiffres, avec une tolérance de 1e-12. Ce sont les nombres que `test-table_continuous_svy.R` épingle pour les mêmes domaines.
- Un plan stratifié et un plan à poids répliqués : comparaison à des appels directs à survey.
- Un plan à deux strates et six unités, dont les variances sont des rationnels exacts, linéarisé à la main.
- gtsummary 2.7.0, `tbl_svycontinuous()` : constantes relevées dans `tb$cards[[1]]` et épinglées sans appel au package. Ses quartiles suivent `qrule = "math"`.
- Sur un plan à poids égaux sans strate ni grappe, les cellules sont celles de `table_outcome()`.

## Gardes

`tests/testthat/test-table_outcome_svy.R` (les étalons ci-dessus, les refus branche par branche, une strate à une seule unité primaire, des poids négatifs, une issue sans variance, la note en anglais et en français, les moteurs de rendu) et les entrées de la jumelle dans `test-family-parity.R` et `test-note_raw.R`.
