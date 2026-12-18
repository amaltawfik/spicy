# ADR 2026-12-18 — Intégration des lots de suite : grappe en data frame, paire emboîtée à poids nuls, plancher insight

**Statut** : les points 1 et 2 sont décidés sous délégation le 18 décembre
2026, à l'intégration des lots `ame2`, `grappes2` et `moteur`. Le point 3
applique le point 3 de la liste du 18.12, approuvé par Amal le même jour.

## 1. Une grappe donnée en data frame est refusée à l'entrée

Constat, exécuté. `cluster = d["region"]` n'est ni une formule ni un nom
ni un vecteur. Chaque moteur le lisait à sa façon.

| Appel | 0.14.1 | Base `481e1167` |
|---|---|---|
| lm ou glm, CR1 ou CR2 | erreur de clubSandwich (« cannot xtfrm data frames ») | la même |
| polr sans poids, une colonne | tableau du vecteur | « needs at least two clusters » |
| polr sans poids, deux colonnes | grappes à deux voies, égales à `sandwich::vcovCL(cluster = ~ptl + race)` | les mêmes |
| polr à poids de fréquence (`MASS::housing`), une colonne | erreurs types fausses, 1,26 au lieu de 0,054 | « needs at least two clusters » |

Décidé : `resolve_cluster()` (`R/abort.R`) refuse tout ce qui n'est pas
atomique avant qu'un moteur ne le lise. Un seul assistant,
`.abort_cluster_type()`, classe `spicy_invalid_input` :

    `cluster` must be a formula, a column name or a vector.
    x It is a data frame with 2 column(s).
    i Pass the column itself (`cluster = data$region`) or a formula
      (`cluster = ~region`).

La lecture propre à plm (`.plm_resolve_cluster()`) appelle le même
assistant. Le retour anticipé de `.cluster_on_positive_rows()`
(`R/vcov.R`), qui laissait passer un data frame, est retiré.

Pesée. Déballer un data frame d'une colonne aurait gardé le cas du polr
sans poids, mais deux colonnes ont deux lectures : `cluster = ~a + b`
croise les colonnes en une seule grappe, sandwich en faisait deux voies.
Le refus tient en une branche et son remède en une ligne. Il retire aux
classes calculées par sandwich des grappes à deux voies que la 0.14.1
donnait sans les documenter. Les offrir pour de bon est une
fonctionnalité nouvelle, proposée à Amal.

Rejoué sur l'arbre d'intégration : un seul message pour lm (CR1, CR2),
polr, deux colonnes, une liste par modèle, une liste dans une liste, un
tibble, la variance classique et plm, qui avait déjà ce refus sur la
base. Le tri univarié garde son refus
propre, dont le texte parle de listes par modèle (noté, non corrigé).

Étalon : « a data frame as cluster is refused before any engine reads
it » (`test-cov-rows.R`). Le vecteur et la formule y égalent
`clubSandwich::vcovCR()` en CR2.

## 2. Une paire emboîtée qui ne diffère que par des lignes de poids nul le dit

Constat, exécuté. Un modèle à poids nuls et le même modèle ajusté sans
ces lignes ne sont pas comparés par `nested = TRUE` : `anova()` de deux
lm ou de deux glm compare la longueur de leurs résidus. L'avertissement
disait « 189 rows, then 177 » avec le remède « Fit the models on the
same rows of the same data », qui n'aide pas : ce sont les mêmes
observations. Dans la 0.14.1, la paire de lm laissait les lignes de
changement vides sans message et celle de glm s'arrêtait sur l'erreur
d'`anova()`.

Décidé : quand les nombres de lignes diffèrent, `nested_data_mismatch()`
(`R/regression_nested.R`) regarde d'abord si les lignes de poids positif
portent les mêmes valeurs et les mêmes poids
(`nested_mismatch_zero_weights()`). Si oui, l'avertissement dit la cause
et le remède :

    `nested = TRUE` could not compare Model 2 with Model 1; the change
    rows of the pair are left empty.
    x One model holds rows of zero weight that the other was fitted
      without: 12 such row(s), then 0.
    i Drop the rows of zero weight from the data and refit, so that the
      two models hold the same rows.

Pesée. Comparer la paire quand même demandait de réajuster un modèle
sans le dire ou de réécrire la comparaison de chaque classe. Le remède
tient en une ligne pour l'utilisateur. Essayé : la paire réajustée donne
F = 10,1933 et p = 0,001673, égaux à `anova()`.

Rejoué : lm dans les deux ordres, 12 lignes puis 7, glm de Poisson avec
et sans cadre gardé. Deux modèles aux poids différents gardent l'ancien
message. Une paire dont les deux modèles ont les mêmes lignes de poids
nul est comparée.

Vu en passant, non corrigé : un glm quasi à poids nuls laisse passer
cinq fois l'avertissement de dispersion de R.

Étalon : « a pair that differs by rows of zero weight alone says so »
(`test-rows_misc.R`).

## 3. Plancher insight 1.8.0, vérifié partout où spicy lit insight

Mesuré le 17.12 : `insight::get_variance()` change de valeur en 1.8.0
(modèle hurdle singulier, modèle à offset). `get_modelmatrix()` d'un
brmsfit garde depuis la 1.8.0 les colonnes d'une interaction ou d'un
terme transformé.

Décidé :

- `insight (>= 1.8.0)` dans la DESCRIPTION et dans `.SPICY_MIN_VERSIONS`.
- Un nouvel assistant dans `R/abort.R`, `.spicy_optional(pkg, what)`,
  pour les lectures facultatives : package absent, il rend `FALSE` et
  l'appelant prend son repli. Package trop ancien, il s'arrête sur
  `spicy_outdated_pkg` (règle 5 de l'ADR du 10.12 : trop ancien n'est pas
  absent).
- Sites : la colonne AME (`R/regression_ame.R`,
  `R/regression_ame_marginal.R`, `R/regression_titlefooter.R`), le cadre
  de repli (`R/regression_frame_fallback.R`), la lecture des libellés
  de variables (`R/regression_render.R`), le R² de Nakagawa délégué
  (`R/regression_frame.R`) et les coefficients standardisés d'un
  brmsfit (`R/regression_frame_stan.R`, dont l'indication conditionnelle
  à la version disparaît).

Trouvé en l'écrivant : un tableau sans colonne AME passait par
`.ame_re_has_re()` (`R/table_regression.R`), donc par insight. Un
insight ancien aurait arrêté tout tableau, avec un sujet qui nomme la
colonne AME. `extras$ame_re` n'est plus calculé que si une colonne AME
est demandée. Son seul lecteur, `.ame_mixed_kind()`, ne tourne qu'avec
une AME.

Rejoué avec insight simulé en 1.7.0 : les tableaux sans AME sortent pour
lm, glm, lm emboîtés, lmer, glmer, lme, glmmTMB gaussien, polr, coxph et
le tri univarié. La colonne AME, le R² délégué (`glmmTMB::Salamanders`,
`nbinom2` : 0,4746 et 0,5771 avec les vraies versions) et les libellés
d'un terme transformé sous `spicy.var_labels = TRUE` sont refusés avec
les deux versions nommées.

Non changé : les familles bêta mixtes restent sans R² de Nakagawa. Leurs
mesures datent d'insight 1.7.0. Lever l'exclusion attend une mesure
sous la 1.8.0.

Étalons : deux tests de `test-abort.R`, le test « a brms design is read
by insight 1.8.0 or later » de `test-stan_bayes_gates_re.R`.
