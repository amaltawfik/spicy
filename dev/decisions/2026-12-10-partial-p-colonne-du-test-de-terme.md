# ADR 2026-12-10 — `"partial_p"` : la valeur p du test d'un terme, dans sa colonne

**Statut** : décidé sous délégation le 2026-12-10 au soir. Amal m'a
laissé la décision (« pour la décision fais ce qu'il y a de plus
pro »). C'est le point A.19 de `dev/points_ouverts_findings.md`, hors
des 24 points du plan de la 0.15.

## Contexte

`show_columns = "partial_f"` ou `"partial_chi2"` imprime la statistique
du test d'un terme et ses degrés de liberté, « 4.54 (2, 26) », sur la
ligne d'en-tête du facteur. Aucune colonne ne montrait sa valeur p, que
`tidy()` calcule pourtant (vérifié le 10.12 en exécutant le main). Avec
`c("partial_f", "p")`, la colonne p porte les p des coefficients à côté
du F et se lit comme le p du F.

## Décisions

1. **Un jeton `"partial_p"`**, sur le modèle de `"ame_p"` et de
   `"rmst_p"` : le p du test, sur la ligne qui porte le test, pour les
   classes qui ont `"partial_f"` ou `"partial_chi2"`, avec le même
   `partial_type`, la même variance et les mêmes degrés de liberté. Il
   est mis en forme comme la colonne `"p"`.
2. **L'en-tête nomme le test**, modèle par modèle : « p (F) » ou
   « p (χ²) ». La colonne `"p"` garde un seul test, celui des
   coefficients.
3. **La colonne peut s'afficher sans la statistique.** La note définit
   alors quand même le test.
4. **Un en-tête renommé garde sa définition.** Sous `column_labels`, la
   note dit « Global p = p-value of the partial F statistic (Type II). ».
   Un `"partial_f"` ou un `"partial_chi2"` renommé garde lui aussi son
   test et son type dans la note.
5. **Sous `p_adjust`, les tests de terme de chaque modèle sont une
   famille à part**, un test par terme, comme dans `tidy()`. La note
   donne cet ajustement sous l'en-tête de la colonne : « p (F): p-values
   adjusted for 3 tests (Holm method). ». Avec `"p_adj"` dans
   `show_columns`, la colonne devient « p adj. (F) » et porte la valeur
   ajustée, comme le fait `"ame_p"`. Il n'y a pas de colonne brute du
   test de terme : `tidy()` et `output = "long"` la portent dans
   `p_unadjusted`.
6. **Pas d'étoiles** sur cette colonne.
7. **Dans `table_regression_outcomes()`**, la famille court sur les
   outcomes, comme celle des coefficients.
8. **Refusé pour un ajustement GEE** (`geeglm`), où le test n'est pas
   défini.
9. **Dans une famille `p_adjust_tables()`, les tests de terme affichés
   forment une famille à part**, comptée sur tous les tableaux de
   l'appel, comme le font les AME et le dRMST. La note le dit sous
   l'en-tête de la colonne : « p (F): p-values adjusted for 5 tests
   across 2 tables (Holm method). ». Un tableau qui ne montre que
   `"partial_f"` et `"partial_p"` entre dans la famille. Avant ce
   croisement il était refusé, faute de p de coefficient.

## Écarté

- **La convention de gtsummary** (`add_global_p()`), qui remplace les p
  des niveaux par le p global dans la même colonne. Elle mêlerait deux
  tests sous un seul en-tête : pour un `coxph` sur `lung`, le p de `age`
  est un Wald, .246, et son test de terme un rapport de vraisemblance,
  χ² = 1.36 (1).
- **Un en-tête « p » sans le nom du test.** Deux colonnes « p » dans le
  même tableau ne se distinguent pas.

La colonne à part, à côté de la statistique, est ce que fait
`car::Anova()` (sortie vue en l'exécutant le 10.12).

## Taille

`R/` +297/−35 contre `7931bad5`, le croisement avec `p_adjust_tables()`
compris, pour une estimation d'environ 300 lignes. Avant la reprise sur
le lot 19 : `R/` +267/−38, tests compris +740/−67.

## Vérification

Par l'agent, en deux phases : son fichier de tests, les fichiers de
rendu, de parité des moteurs, d'i18n et de jetons, sous CI puis hors CI,
sans échec, aucun cliché accepté sous CI. Étalons : `car::Anova()` et
les p de `tidy()`. La phrase de la vignette des prédicteurs catégoriels
(F = 3,13 sur 3 et 1195 ddl, p = .025) est vérifiée par exécution.

Par moi : diffs de `R/` des deux phases relus.

Croisement avec l'étape 2 du lot 13, trouvé par l'agent à sa reprise sur
`43c33d7d` : sous `se_layout = "inline"`, le tableau plantait dans
`.reg_inline_groups()`, parce que la colonne de `partial_p` porte deux
types de lignes. Corrigé en une ligne, testé pour les quatre
dispositions et pour `table_regression_outcomes()`.

Vu en passant et corrigé : le format de nombre Excel de la cellule
prenait le séparateur de milliers sous `big_mark`. Sans effet visible,
un p reste sous 1. Le même défaut existait pour `"rmst_p"` et
`"risk_diff_p"` : corrigé dans le même lot.

Croisement avec `p_adjust_tables()`, écrit à la reprise sur le lot 19
(décision 9). Sur la pointe reprise, les fichiers de tests de
`partial_p` (147 attentes) et de `p_adjust_tables()` (266 attentes)
passent.

Liste complète, exécutée par l'agent le 11.12 : avant la reprise sur le
main, vingt-deux fichiers sous CI (transform, titlefooter, table_stack,
outcomes, tokens, refus, i18n, dispositions, rendu, vue typée, parité
des moteurs) et quatre hors CI (refus, trois fichiers de rendu), sans
échec. Après la reprise sur `17616af9`, sans conflit : dix-sept fichiers
sous CI, dont ceux que donne un grep des fonctions touchées, sans échec.
Contrôles statiques propres, aucune variable globale indéfinie. Deux
clichés changent : `i18n.md` (les deux clés nouvelles) et
`refusal_messages.md` (une ligne par classe refusée pour le jeton).

Par moi, le 11.12 : la suite entière sur l'arbre du lot (`3ad36a9d`, en
quatre processus), 352 fichiers et 61 452 attentes, sans échec ni
erreur, aucun cliché nouveau. Le lot est ensuite reposé sur le main
(deux correctifs de tests et de `polr` entre-temps, fichiers disjoints).

Non vérifié : aucun rendu regardé à l'image, site non rendu.

Commits sur le main : `676e960b`, `6ec01304`, `2974a7d9`, `7004e1f4`,
`6d168b69`. NEWS : `d84825d6`.

Barrière du 2026-12-11 sur `946acba7`, arbre inchangé du début à la fin :
suite de 352 fichiers sans échec ni erreur (61 454 attentes), check
fidèle à 0 erreur, 0 avertissement et 0 NOTE, fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
