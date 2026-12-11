# ADR 2026-12-10 — Casse d'une phrase de note après un libellé

**Statut** : décidé par Amal en deux temps. Le 2026-12-10, la minuscule
après un libellé, sauf nom propre et sigle (« je suis ok »). Le
2026-12-11, devant l'écart avec l'APA en anglais : si les autres guides
font comme l'APA, on corrige (« Si de la meme manière on corrige »). Ils
le font. C'est le point C.27 de `dev/points_ouverts_findings.md`, hors
des 24 points du plan de la 0.15.

## Contexte

Une phrase de note ouverte par le nom d'un modèle, d'un panneau ou d'un
outcome commençait tantôt en minuscule (« Dentist: coefficients
exponentiated… »), tantôt en majuscule (« BMI: Rows with missing values
removed: 12. », « Employment: Reference outcome: Employed. »). La casse
dépendait du code qui posait le libellé, pas d'une règle.

Les normes (fiche de mémoire des normes relues, section du 2026-12-11).
Toutes ces lectures sont celles d'un agent, dans les PDF de la
bibliothèque. Je n'ai pas relu les pages moi-même.

- Lexique de l'Imprimerie nationale, p. 39 : capitale « Après un
  deux-points, lorsqu'il annonce une citation fictive ou réelle en style
  direct (mais non quand il précède une explication ou une
  énumération) ».
- APA 7, § 6.13, p. 165 : capitale pour « the first word after a colon
  if what follows the colon is a complete sentence ». Le § 6.5 (p. 156
  et 157) le redit. Les listes du manuel l'appliquent après un libellé :
  « number: The table number (e.g., Table 1) appears above the table »,
  mais « stub heading: heading that describes the leftmost column ».
  Aucune note de ses tableaux modèles n'a la forme « libellé : texte ».
- Chicago, 18e éd. (2024), § 6.67 : « When, however, a colon introduces
  one or more complete sentences […] the first word that follows the
  colon should be capitalized. » La 17e édition gardait la minuscule
  devant une seule phrase.
- AMA, 11e éd. (2020) : aucune règle explicite pour une phrase unique.
  L'exemple du § 8.2.3 met la capitale, et le § 10.1 dit « The first
  word of every complete sentence should be capitalized. »
- AP : capitale devant une phrase complète (source secondaire). MLA :
  minuscule. L'usage britannique (New Hart's Rules) serait la minuscule,
  non vérifié.

## Décisions

1. **En français, la phrase écrite par spicy commence en minuscule après
   un libellé suivi d'un deux-points**, toujours (Lexique).
2. **En anglais, un fragment prend la minuscule et une phrase complète
   garde sa capitale** (APA, Chicago 18, AMA) : « Model 1: p-values
   adjusted for 3 tests (Holm method). », mais « Model 2: Each model is
   fit on its own complete cases. ».
3. **Une phrase complète se reconnaît par un registre**,
   `.COMPLETE_SENTENCE_KEYS` : 34 clés du catalogue dont la phrase
   anglaise a un sujet et un verbe conjugué. `.complete_sentence()`
   compare le texte au gabarit de chaque clé, ses trous lus comme un
   texte quelconque. Les sites qui construisent une note n'ont donc
   aucune marque à porter jusqu'au libellé. Une phrase dont la première
   partie est un fragment (« Singular fit: the random-effect
   structure … ») compte comme un fragment.
4. **Gardent leur capitale dans les deux langues** : un nom propre (Cox,
   Poisson, Wald, Holm et les autres noms de méthodes, de tests et de
   mesures), un sigle, son pluriel compris (« CIs »), et un symbole
   d'une seule capitale (« N = 1200 », « R² », « F-test », « C-index »).
5. **« P-values », « T-test », « Z-test » et « G-computation »
   deviennent « p-values », « t-test », « z-test » et
   « g-computation »**, comme spicy les écrit à l'intérieur d'une phrase.
6. **Une phrase qui s'ouvre elle-même par un libellé du tableau garde la
   casse que l'utilisateur lui a donnée** : « Panel 1: Death: logistic
   regression », « Model 1: Global p: p-values adjusted … ». Les
   libellés sont les noms des modèles et des outcomes, les en-têtes de
   `column_labels` et les libellés des lignes. Le tableau les note dans
   ses cadres (`info$note_heads`) et `.note_label_heads()` les relit : la
   casse est la même dans le tableau seul et dans une pile. Ils sont
   comparés comme du texte, jamais lus comme des motifs. Un libellé
   ouvre la phrase quand une ponctuation le suit. Un en-tête de
   `column_labels` l'ouvre aussi devant une espace, parce qu'une phrase
   nomme une statistique par son en-tête : « A: Std. Error in
   parentheses. ». Un nom de modèle ne le fait pas, sans quoi un modèle
   nommé « Adjusted » garderait la capitale de « Adjusted for age and
   sex. ».
7. **Une phrase tapée par l'utilisateur garde sa casse** (`note_add`, une
   note entière passée à un panneau, une source).
8. **Dans le doute, le texte reste tel qu'il est écrit.**
9. **Un seul passage**, `.case_after_label()`, appelé par les helpers qui
   posent le libellé (`.model_line()`, la fusion des notes d'une pile, la
   phrase d'ajustement sous l'en-tête d'une colonne) et non phrase par
   phrase. `lowercase_first()` reste la fonction qui abaisse le premier
   mot.

## Écarté

- **La minuscule partout en anglais**, ma proposition du 10.12 :
  contraire à l'APA, à Chicago 18 et à l'exemple de l'AMA.
- **Une marque « phrase complète » portée par chaque site qui écrit une
  phrase** : des dizaines de sites à toucher, et une marque qui se perd
  au premier `paste()`.
- **Chercher un verbe dans le texte** pour décider : pas fiable.

## Limites

- Le registre se tient à la main. Une clé nouvelle dont la phrase
  anglaise est complète doit y entrer, sinon elle perd sa capitale après
  un libellé.
- Un gabarit remplacé par `spicy.labels` est reconnu par sa clé : le
  texte de l'utilisateur est alors tenu pour une phrase complète.
- « Overall = the whole analytic sample. » de `table_outcome()` ne suit
  aucun libellé aujourd'hui, la pile refuse ce tableau (vérifié par
  l'agent en l'exécutant). Si la pile l'accepte un jour, une définition
  de la forme « X = … » devra garder son terme.

## Taille

`R/` +298/−84 contre `946acba7`, sur cinq fichiers, et les tests
+804/−83. La proposition du 10.12 comptait une fonction et ses appels.
La liste des libellés et la refonte de `lowercase_first()` (mot lu sans
ce qui le suit, symboles, articles élidés) sont venues ensuite. La règle
anglaise seule : `R/` +74/−5, pour une estimation d'une quarantaine de
lignes plus le registre. L'en-tête tapé gardé devant une espace et le
motif partagé de `.complete_sentence()` : `R/` +54/−11.

## Vérification

Par l'agent du lot, exécuté : après la reprise sur `946acba7`, sans
conflit, 31 fichiers de tests sous CI sans échec ni erreur, aucun cliché
changé, contrôles statiques propres, aucune variable globale indéfinie.
Le croisement avec `partial_p` a son test : « p (F): p-values adjusted
for 3 tests (Holm method). » seul et dans une pile, et l'en-tête renommé
« Global p » qui garde sa casse.

Par moi : le diff de `R/` relu le 11.12, les 34 gabarits du registre lus
un par un, l'exemple de NEWS vérifié contre le code publié en
l'exécutant (un tableau de Cox à deux modèles, « Crude: Concordance
C = 0.55 (SE = 0.03). » dans la 0.14.1).

Suite entière sur la pointe empilée (la casse puis l'étape 3 du lot 13,
`fe03c467`, en quatre processus) : 354 fichiers, 62 151 attentes, aucune
erreur, six attentes en échec dans cinq fichiers que la liste de l'agent
n'avait pas (`component_blocks`, `i18n_language`, `mlogit_two_segment`,
`regression_frame_flexsurv_selection`, `table_regression`). Toutes
figeaient l'ancienne casse après un libellé : « Heckman: Outcome
observed for 428 of 753 », « Modèle 2 : L'IC à 95 % est … ». Un agent a
relu chaque sortie contre la règle avant de mettre l'attente à jour, et
les cinq fichiers relancés passent (2 454 attentes).

Commits sur le main : `99b80caa`, `cc485ec3`, `da62146e`, `0a521c3a`,
puis `e56e4121` (en-tête tapé, motif partagé) et `3ad54e45` (attentes).
NEWS : `6046380c`.

Barrière du 2026-12-11 sur `1c9abc78`, arbre inchangé du début à la fin :
suite de 354 fichiers sans échec ni erreur (62 157 attentes), check
fidèle à 0 erreur, 0 avertissement et 0 NOTE, fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
