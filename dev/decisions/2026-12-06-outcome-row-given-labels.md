# ADR 2026-12-06 — Les libellés donnés l'emportent sur la ligne Outcome

**Statut** : décidé par Amal le 2026-12-06 (« Les noms donnés
l'emportent »), avant l'envoi de la 0.15.0.

## Contexte

La ligne Outcome, nouvelle dans ce cycle, nomme la variable dépendante
de chaque modèle. Elle apparaissait dès que les modèles n'avaient pas
tous la même VD et que les en-têtes ne nommaient pas les VD : modèles
nommés dans la liste ou par `model_labels`, ou VD partagée par plusieurs
modèles. En relisant un .docx le 2026-12-06, Amal a vu « Well-being |
BMI » en en-tête et, dessous, « Outcome | wellbeing_score | bmi » : deux
lignes qui disent la même chose, la seconde avec le nom de la variable.

## Décision

Un libellé donné à chaque modèle (noms de la liste ou `model_labels`)
suffit : pas de ligne Outcome par défaut. La ligne reste par défaut sous
les en-têtes de spicy (« Model 1 », « Model 2 »…) : modèles sans nom qui
partagent une VD avec d'autres, emplacements laissés sans nom d'une
liste en partie nommée. Elle reste aussi pour un modèle de sélection à
côté d'une autre classe, où elle nomme la variable de sélection.
`outcome_labels` la force (un libellé par modèle) ou la retire
(`FALSE`).

La même règle vaut par panneau avec `layout = "stacked"` et dans
`table_stack()`. Un panneau étiqueté par l'utilisateur (nom dans `...`
ou dans la liste, `panel_labels`, `model_labels`, titre tapé) ne prend
pas de ligne. Un panneau « Panel k » ou « Model k » en prend une quand
les panneaux ont des VD différentes.

## Mise en œuvre

- `table_regression()` : condition de la ligne par défaut
  (`all_labeled`), hors modèle multinomial éclaté en colonnes.
- `.reg_stacked_panel_labels()` et `.stack_panel_labels()` posent un
  attribut `typed` (un drapeau par panneau), lu puis retiré par
  `.table_stack_impl()` et passé à `.stack_outcome_rows()`.
- Tests : la règle elle-même (test-table_regression.R,
  test-table_stack.R), et des libellés explicites là où un test porte
  sur le rendu de la ligne (gt, tinytable, Word, Excel, console). L'oracle
  `.st_expect_oracle()` reçoit `typed`.
- Aide de `outcome_labels`, de la disposition empilée et de
  `table_stack()`, vignette `table-regression`, puce de NEWS.
