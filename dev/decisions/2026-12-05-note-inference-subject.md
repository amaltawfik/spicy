# ADR 2026-12-05 : la phrase d'inférence de la note suit les colonnes affichées

**Statut** : mis en œuvre le 2026-12-05, dans la 0.15. Amal a retenu l'option B le 2026-12-05 (« si tu penses que B est le plus propre et robuste et pro go, réfléchis comme un concepteur pro de logiciel »). La conception de détail a été arrêtée sous délégation. Cet ADR amende la règle D de l'ADR du 2026-11-19 (`2026-11-19-note-inference-labels.md`).

## Contexte

Sous un modèle mixte, un modèle de sélection ou une variance par grappes, la note dit sur quelle loi les coefficients sont testés. Les phrases publiées dans la 0.14.1 s'ouvraient sur « P-values: » et nommaient un test. Celles des modèles de sélection et de l'argument `df`, écrites pendant le cycle 0.15, disaient « P-values and CIs: » et nommaient une loi.

Trois constats, établis par exécution sur main c4c26a2d :

1. Dans tous les chemins qui impriment la phrase, l'intervalle d'un coefficient emploie le quantile de la loi de sa valeur p. Un `lmer()` ajusté avec lmerTest sur 17 ddl a un multiplicateur de 2,1098. Un `lme()` emploie ses 161 ddl de contenance. Un `lm` ou un `glm` sous `"CR2"` emploie les ddl de Satterthwaite de chaque coefficient. Un `lmer()` sans lmerTest, un `glmer()` et un glmmTMB emploient la loi normale.
2. La phrase sortait à l'identique quelles que soient les colonnes. `show_columns = c("b", "se", "ci")` imprimait « P-values: Satterthwaite t-test. » sous un tableau sans colonne p et ne disait rien de l'intervalle.
3. Le tableau à plusieurs modèles n'affiche pas d'intervalle par défaut. Une phrase fixe « P-values and CIs » y nommerait une colonne absente.

## Options

| | Ce qui change | Ce qui reste |
| --- | --- | --- |
| A | Le texte seul : les phrases nomment la loi et les deux objets, « P-values and CIs: t distribution with Satterthwaite df. » | Une phrase qui parle d'intervalles sous un tableau qui n'en affiche pas, ou de valeurs p sans colonne p |
| B | A, et le sujet suit les colonnes affichées | Rien |
| C | Rien | Les deux défauts |

B est retenue. Elle applique une règle que la note suit déjà ailleurs : la phrase des intervalles bayésiens et celle de l'exponentiation ne sortent que si la colonne dont elles parlent est affichée.

## Décisions

1. **Le sujet dit ce que le tableau montre et que la loi gouverne.** Côté tests : « P-values » si la colonne `p` est affichée ou si des étoiles marquent une colonne de coefficient, à défaut « Tests » si `t` ou `df` est affiché. Côté intervalles : « CIs » si la colonne `ci` est affichée et si l'intervalle du modèle est un intervalle de Wald sur cette loi. Cinq sujets en sortent : « P-values and CIs », « P-values », « CIs », « Tests and CIs », « Tests ». Quand aucun côté n'est affiché, le modèle n'a pas de phrase : c'est le cas d'un tableau `b` + `se`.

2. **Le sujet se calcule par modèle.** Deux modèles d'un même tableau peuvent recevoir deux sujets, et l'attribution par modèle (« Model 2: … ») les sépare. Les ddl de plusieurs modèles ne fusionnent en une phrase que si leurs sujets sont identiques.

3. **Liste d'autorisation pour l'intervalle.** L'intervalle entre dans le sujet quand `ci_method` vaut `"wald"` ou `"satterthwaite"`. Une méthode ajoutée plus tard reste hors du sujet tant qu'elle n'est pas classée. La phrase dit alors moins, jamais trop.

4. **Les AME sans phrase propre suivent la phrase des coefficients.** Quand les AME d'un modèle sont testés sur la loi de ses coefficients et qu'aucune phrase « AME inference » ne parle pour lui, `ame_p` et les étoiles d'une colonne `ame` comptent pour « P-values », `ame_df` pour « Tests », `ame_ci` pour « CIs ». Un `lme()` à ddl communs garde donc sa phrase sous un tableau d'AME seuls, comme un `glmer()`, un glmmTMB et tout modèle sous `df`. Un `glm` sous `"CR2"` a sa phrase d'AME : sous un tableau d'AME seuls, la phrase des coefficients ne sort pas. Un seul prédicat dit qu'un modèle a sa propre phrase d'AME (`.ame_own_sentence()`), lu par le sujet et par les constructeurs des phrases d'AME.

5. **La phrase nomme la loi, jamais le test.** « CIs: Satterthwaite t-test. » serait faux.

   | Avant | Après |
   | --- | --- |
   | Satterthwaite t-test | t distribution with Satterthwaite df |
   | Satterthwaite t-test, cluster-robust df | t distribution with cluster-robust Satterthwaite df |
   | Wald z-test, large-sample approximation | normal distribution, large-sample approximation |
   | t-test with containment df | t distribution with containment df |

   Les libellés de `df` et des modèles de sélection nommaient déjà une loi et ne changent pas.

6. **Les clés publiées sont retirées et remplacées.** Les clés de `spicy.labels` sont un contrat public : une clé inconnue est refusée. Ajouter un trou à une clé publiée aurait changé son contrat sans bruit, et une surcharge écrite pour la 0.14.1 aurait produit une phrase fausse. Les treize clés `note_pvalues_*` sont retirées, dont quatre publiées dans la 0.14.1 (`note_pvalues_satterthwaite_cr`, `note_pvalues_satterthwaite`, `note_pvalues_wald`, `note_pvalues_containment`). Elles sont remplacées par cinq phrases-cadres (`note_inference_p_ci`, `note_inference_p`, `note_inference_ci`, `note_inference_tests_ci`, `note_inference_tests`), à deux trous pour la portée de `df` et la loi, et par treize libellés de loi `note_dist_*`. Le patron existait déjà : `note_std_errors_single = "Std. errors: %s."` et ses libellés à part.

7. **Un seul endroit compose la phrase.** `.df_note()` et `.mixed_inference_label_for_frame()` rendent la loi et la portée. `.inference_shown()` dit ce que le tableau montre pour un modèle, `.inference_subject_key()` en tire la clé du sujet, et `build_mixed_inference_footer_block_from_frames()` assemble.

8. **Les phrases d'AME nomment la loi et suivent la même condition.** « AME inference: t distribution with Satterthwaite df. » et « AME inference: t distribution with the smallest df among the coefficients each effect depends on. » remplacent les formes en « t-test ». Elles ne sortent que si le tableau montre un test ou un intervalle d'AME : colonne `ame_p`, `ame_ci` ou `ame_df`, ou étoiles à côté de `ame` (`.ame_inference_shown()`). Elles sortaient sous `show_columns = c("b", "se", "ame", "ame_se")`, où rien de ce qu'elles décrivent n'est affiché (constaté par exécution sur un logit sous `"CR2"` et sur un `lmer()` de lmerTest à ddl différents).

## Ce qui a été écarté

- **Garder les clés et y glisser le sujet.** Écarté par la décision 6.
- **Toucher aux autres phrases.** La phrase « Std. errors », les phrases d'intervalle (« 95% CIs: profile likelihood. ») et le calcul des valeurs sont hors du lot. Aucun nombre ne change.

## Gardes

- `tests/testthat/test-mixed_inference_footer.R` : les cinq sujets et l'absence de phrase, ce que le tableau montre (étoiles, `t` et `df`, intervalles, colonnes d'AME), la phrase sous chaque jeu de colonnes, deux modèles à sujets différents, `table_stack()`, le tableau d'AME seuls avec la valeur p recalculée sur la loi annoncée, le refus d'une clé retirée, la condition d'affichage des deux phrases d'AME.
- `tests/testthat/test-note_inference_labels.R` : l'invariant sur les ajustements de `helper-class-fixtures.R`. Chaque fois que la note nomme les intervalles dans son sujet, le multiplicateur `(conf.high - estimate) / std.error` des lignes B vaut le quantile de la loi annoncée, sous la variance par défaut et sous `"CR2"` quand la classe l'accepte. Une classe future ne peut donc pas annoncer une loi que ses intervalles ne suivent pas.
- Clichés : `_snaps/df_argument.md`, `_snaps/i18n.md`, `_snaps/regression_frame_glmmTMB.md`. Seules les phrases d'inférence y bougent.

## Limites connues

- Le message que lme4 reçoit une fois par session dit encore « Wald z-tests ». C'est un message et non une phrase de la note. Corrigé le 2026-12-08 (ADR 2026-12-08-defauts-connus).
- Dans `table_stack()`, la phrase d'inférence vient après celle des effets aléatoires quand les panneaux n'ont pas le même sujet, parce que `merge_kind()` (`R/table_stack.R`) place d'abord les phrases que tous les panneaux portent, puis celles d'une partie des panneaux. L'ordre est antérieur au lot. Corrigé le 2026-12-08 (ADR 2026-12-08-defauts-connus).
- `table_continuous_lm()` garde « P-values: Satterthwaite t-test, cluster-robust df. ». Les tableaux descriptifs nomment le test de leurs valeurs p (décision du 2026-10-24), et le lot ne les touche pas. Corrigé le 2026-12-08 (ADR 2026-12-08-defauts-connus).
- Les clés françaises nouvelles (cinq sujets, treize lois, deux phrases d'AME) attendent la relecture d'Amal.

## Taille mesurée

Estimation donnée à Amal avant de coder : 60 à 80 lignes dans `R/` et 150 dans les tests, pour un thème qui en comptait 115. L'inventaire fait avant le code prévoyait 85 à 110 et 150 à 190. Mesure sur les trois commits (`git diff --numstat 120dbe82..d6377ebc`) :

| | Ajoutées | Retirées |
| --- | --- | --- |
| Code de `R/`, hors catalogue et aide | 168 | 57 |
| Catalogue des libellés (`R/i18n.R`, `R/i18n_fr.R`) | 51 | 32 |
| Aide (roxygen) | 14 | 7 |
| Tests | 473 | 73 |
| Clichés | 29 | 24 |

Le code fait plus du double de l'estimation et les tests le triple. L'estimation était trop basse. Le sujet demande quatre petites fonctions là où une condition était comptée, et deux blocs de tests pèsent à eux seuls 358 lignes : la section sur le sujet (274 lignes) et l'invariant sur toutes les fixtures (84 lignes). La décision 8 s'est ajoutée en cours de lot, pour 27 lignes de code et 72 de tests.
