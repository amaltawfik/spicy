# ADR 2026-12-10 — Disposition des cellules : `ci_layout` et `se_layout`

**Statut** : décidé sous délégation les 10 et 11.12.2026, dans le
périmètre fixé par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »).
C'est le point 13 de `dev/_source/2026-12-09/plan_0.15.md`, en trois
étapes. Les étapes 1 et 2 sont sur le main local. L'étape 3 (`"below"`)
est en cours : ses décisions sont à la fin de la fiche.

## Contexte

Un tableau de régression publié met rarement l'intervalle dans deux
colonnes. Les revues de santé écrivent « 1.23 [0.98, 1.54] » dans une
cellule, les économistes l'erreur standard entre parenthèses à côté ou
sous le coefficient. Dans la 0.14.1, seule la console joignait les deux
bornes. Les moteurs riches, Excel, Word et `as.data.frame()` gardaient
deux colonnes, `LL` et `UL`, et l'erreur standard avait toujours sa
colonne.

## Décisions

1. **Deux arguments, un par statistique.** `ci_layout` vaut `"split"`
   (défaut, deux colonnes), `"joined"` (une cellule, « [0.98, 1.54] »)
   ou `"inline"` (dans la cellule de l'estimation). `se_layout` vaut
   `"column"` (défaut) ou `"inline"` (entre parenthèses dans la cellule
   de l'estimation). Les deux se combinent : « 0.52 (0.11) [0.30,
   0.74] » sous l'en-tête « B (SE) [95% CI] ». Ils valent pour toutes
   les estimations du tableau (coefficients, AME, dRMST, dRisk, tailles
   d'effet partielles).
2. **Les délimiteurs sont ceux du style.** Les crochets et le séparateur
   de l'intervalle viennent de `spicy_style(ci_brackets = , ci_sep = )`,
   comme dans la console. L'erreur standard prend des parenthèses.
3. **Une cellule composée est du texte, dans toutes les sorties.** Excel
   et `as.data.frame()` compris, où la colonne porte le nom de son
   en-tête. `tidy()`, `output = "long"` et `as_structured()` gardent les
   nombres. Le contrat structuré dit la disposition :
   `ci_pairs$layout`, `anchor` et `col_meta$in_cell`.
4. **Alignement.** Sous `align = "decimal"`, les parties d'une cellule
   composée s'alignent chacune sur sa marque décimale, en console comme
   dans les moteurs. Un blanc d'alignement à gauche reste à l'intérieur
   du délimiteur, comme la console le fait pour un crochet. Un blanc à
   droite sort de la parenthèse : « (0.00)     ». Sous `"center"` et
   `"right"`, la cellule composée suit ce que fait l'intervalle joint
   dans la même sortie.
5. **Parties non définies.** Un niveau de référence ou un coefficient
   aliasé garde un seul tiret. Après un nombre, une erreur standard ou
   un intervalle non défini laisse sa place blanche : un tiret entre
   l'estimation et l'intervalle se lirait comme une étendue.
6. **Orphelins.** Une erreur standard ou un intervalle dont le tableau
   ne montre pas l'estimation garde sa colonne, avec un avertissement
   classé `spicy_ignored_arg`. Posé sur un tableau sans intervalle ou
   sans erreur standard, l'argument est ignoré avec le même
   avertissement.
7. **Piles.** Dans `table_stack()`, un panneau `"joined"` ou `"inline"`
   sous un panneau `"split"` prend sa propre rangée d'en-tête. Des
   panneaux aux décimales différentes gardent chacun leur alignement,
   dans les moteurs comme en console.
8. **Les étoiles suivent l'estimation.**

## Écarté

- Un jeton de `show_columns` pour la cellule composée, que le plan
  prévoyait. La disposition ne change pas ce que le tableau montre, et
  un jeton aurait doublé chaque statistique (`ci`, `ci_joined`,
  `b_ci`…).
- Le séparateur « to » codé en dur du plan (« 1.23 (0.98 to 1.54) »).
  Le style règle déjà les crochets et le séparateur de l'intervalle. Un
  second réglage aurait pu contredire le premier.
- La correspondance partielle des valeurs (`"jo"`, `"inl"`) n'est pas
  refusée : c'est celle de `spicy_match_arg()` pour tous les arguments
  du package.
- L'en-tête « dRMST (365) (SE) [95% CI] » garde ses deux parenthèses de
  suite : l'horizon entre parenthèses est déjà publié.

## Taille

| Étape | Estimation du plan | Mesuré (`R/`) | Tests |
| --- | --- | --- | --- |
| 1, `"joined"` | 120 à 180 lignes | +220/−17 | +212 |
| 2, `"inline"`, première version | 250 à 350 lignes | +693/−25 | +392 |
| 2, corrections de l'audit | | +101/−48 | +280 |
| 3, `"below"`, corrections de l'audit comprises | 500 à 800 lignes | +890/−109 | +987 |

L'étape 2 dépasse parce que la cellule composée traverse chaque sortie :
console, trois moteurs, Excel, Word, `as.data.frame()`, le contrat
structuré et la pile, avec l'alignement partie par partie dans chacune.
L'étape 3 dépasse de peu son estimation, par les corrections de l'audit
et l'alignement des entiers étoilés sous `digits = 0`.

## Vérification

Étape 1, par l'agent puis par moi : fichiers du lot verts, 33 appels
sans l'argument identiques avant et après (audit).

Étape 2. Audit indépendant (un agent qui n'avait pas écrit le code,
arbre `d89890d2` contre `824fa6ba`) : 34 appels sans les deux arguments
identiques avant et après, et chaque cellule composée se recompose
depuis les colonnes séparées du même tableau, sans écart, pour douze
classes de modèles et une vingtaine de formats. Huit points autour, tous
corrigés : trois tirets au lieu d'un pour un coefficient aliasé dans les
moteurs, tiret lu comme une étendue après une composante de variance,
blancs à l'intérieur des délimiteurs dans une pile aux décimales
différentes, blanc à droite dans la parenthèse, cellule sous `"center"`
et `"right"`, message de l'avertissement d'orphelin, documentation, un
commentaire mal placé. Les tests ont gagné un étalon indépendant : la
cellule attendue se recompose depuis le tableau `"split"` et `"column"`.

Par moi : diff des corrections relu, contrôles de `man/` propres sur
l'arbre repris par-dessus `30ffa564`. Suite entière sous CI sur cet
arbre (`43c33d7d`, 350 fichiers, 60 875 attentes) : aucune erreur, un
test en échec, `test-regression_frame_rms.R`, qui ne tient pas à ce lot.
Il cherchait dans le data frame le libellé donné à une ligne
d'interaction, que le lot des libellés d'interaction a fait passer sous
un en-tête. Le tableau est juste (exécuté :
`main_checks/probe_rms_label2.R`, la console porte le libellé). Test
corrigé (`334d02dc`), fichier relancé vert. Les quatre fichiers qui se
comportent autrement hors CI passent aussi sur cet arbre (695 attentes).

Le croisement avec la colonne `partial_p`, vérifié par l'agent de ce
lot-là après sa reprise sur `43c33d7d`, a montré un plantage sous
`se_layout = "inline"`, corrigé dans son lot.

Non vérifié : aucun rendu regardé à l'image. Les sorties Word et Typst
sont lues dans leur source.

Commits : étape 1 `8aec047b`, `576731c8`. Étape 2 `c294a755`,
`59c0ac12`, `533b77c0`, `93793ee6`, `43c33d7d`.

## Étape 3, `"below"` : décisions envoyées à l'agent

- Une ligne physique par statistique sous la ligne de l'estimation, sans
  saut de ligne dans une cellule. La ligne n'existe que si une colonne
  au moins porte la statistique pour ce terme.
- Les 12 combinaisons de `se_layout` et de `ci_layout` sont acceptées,
  la ligne de l'erreur standard avant celle de l'intervalle.
- La marque décimale de la statistique tombe sous celle de l'estimation,
  les délimiteurs débordent.
- La note nomme le délimiteur réel du style : « Standard errors in
  parentheses. », « 95% CIs in brackets. ».
- `tidy()`, `glance()` et `output = "long"` ne changent pas.

Décisions prises en cours de lot :

- Le contrat structuré reste en version 5. La 0.14.1 est en version 4,
  et la 5 date de ce cycle (`add_rows`) : elle n'a jamais été publiée.
  Elle gagne les rôles de ligne `below_se` et `below_ci`,
  `col_meta$below` et `ci_pairs$layout = "below"`.
- Sous `digits = 0`, la fin des unités de la statistique tombe sous
  celle de l'estimation.
- La note nomme la statistique par l'en-tête de sa colonne, tel que
  l'utilisateur l'a tapé sous `column_labels`. Avec `column_labels =
  c(ci = "Interval")` et `ci_level = 0.9`, elle dit « Interval in
  brackets. » et le niveau n'apparaît plus, comme dans le tableau en
  colonnes sous le même libellé. Laissé.
- Excel : l'estimation sans étoiles reste un nombre, les lignes du
  dessous sont du texte aligné à droite. L'aide le dit. Un format de
  nombre qui réserve la largeur de la parenthèse alignerait l'erreur
  standard sous une estimation sans étoiles, et rien de plus : non
  fait, à proposer si un utilisateur le demande.
- Word : cellules centrées, remplies d'espaces de chiffre.

Audit indépendant de l'étape 3 (arbre `d37485f6` contre `43c33d7d`).
Conformes par exécution : 28 appels sans `"below"` identiques avant et
après sur dix vues, chaque cellule du dessous se recompose depuis le
tableau en colonnes pour neuf classes de modèles et les six combinaisons
qui contiennent `"below"`, la marque décimale tombe sous celle de
l'estimation pour `digits` de 0 à 3 et quatre styles, les notes de six
styles, les refus. Quatre défauts, envoyés à l'agent : la note annonçait
des parenthèses quand seul β est affiché et que l'erreur standard reste
dans sa colonne, une estimation étoilée de trois chiffres sortait d'une
colonne en console sous `digits = 0` avec l'intervalle dessous,
l'avertissement des orphelins employait un seul verbe pour deux
arguments, l'aide disait d'Excel deux choses fausses. Un défaut
antérieur au lot, vu au passage : dans les moteurs, la cellule étoilée
n'est pas alignée sous `digits = 0`.

Corrections, relues par moi le 11.12. La note se lit sur les groupes que
le tableau a posés (`col_meta$below`) : elle ne nomme une statistique
que si une ligne du dessous la porte. Un entier étoilé compte ses
étoiles après les unités, dans la console et dans les moteurs
(`.is_starred_int()`, séparateurs de milliers compris). L'avertissement
des orphelins dit une phrase par argument quand les deux dispositions
diffèrent. L'aide dit ce qu'Excel fait. Le défaut antérieur au lot est
corrigé du même coup : dans la 0.14.1, une estimation étoilée sous
`digits = 0` n'est pas alignée dans les moteurs (reproduit sur le code
publié), et NEWS le dit.

Croisements avec `partial_p`, `p_adjust_tables()` et la casse, sur la
pointe empilée, par un agent qui n'avait écrit aucun des trois lots. Par
exécution : les six combinaisons qui contiennent `"below"` sur un `lm`,
un `glm`, un `coxph` et `table_regression_outcomes()`, en console, dans
`as.data.frame()`, en tinytable et en Excel. La statistique du test et
son p restent sur la ligne du test, et aucune ligne du dessous ne se
pose sous un en-tête de facteur ni sous un niveau de référence. Dans une
famille `p_adjust_tables()`, les p ajustés égalent `p.adjust()` des p
bruts réunis et les lignes du dessous sont intactes. Dans une pile, la
phrase des lignes du dessous suit la règle de casse. Rien à corriger
dans `R/` pour ces croisements. Un défaut trouvé à côté : un en-tête
renommé perdait sa majuscule après le libellé d'un panneau (« A: std.
Error in parentheses. »). Il est corrigé dans le lot de la casse.

Une image regardée : un `lm` en `se_layout = "below"` avec `"partial_f"`
et `"partial_p"`, rendu par tinytable. L'erreur standard est sous B, le
test reste sur la ligne du terme.

Limites laissées à ce stade, hors du réglage par défaut, puis levées
(voir la suite en fin de document). Des étoiles en lettres
choisies par l'utilisateur ne sont pas lues comme des étoiles pour
l'alignement. Un `ci_sep` fait d'une virgule sans espace peut se lire
comme un séparateur de milliers dans une ligne du dessous.

Suite entière sur la pointe empilée avec le lot de la casse
(`fe03c467`, en quatre processus) : 354 fichiers, 62 151 attentes,
aucune erreur. Les six attentes en échec tenaient à la casse, pas à ce
lot (voir son ADR).

Commits de l'étape 3 sur le main : `d9117ea4`, `7e147290`, `7a3142a5`,
`577412f1`, et les tests des croisements dans `e56e4121`. NEWS :
`6046380c`.

Barrière du 2026-12-11 sur `1c9abc78`, arbre inchangé du début à la fin :
suite de 354 fichiers sans échec ni erreur (62 157 attentes), check
fidèle à 0 erreur, 0 avertissement et 0 NOTE, fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.

## Suite du 2026-12-11 : les limites levées

Amal a demandé d'expliquer les limites laissées, puis de tout corriger.
Chacune a d'abord été rejouée sur le main (`6a09bb46`).

Les deux limites d'alignement avaient la même cause : l'aligneur
devinait, d'après les caractères de la cellule finie, ce que le tableau
sait déjà.

1. **Le marqueur vient du tableau.** `.STAR_SUFFIX` et
   `.is_starred_int()` reconnaissaient une étoile à sa forme, un signe
   qui n'est ni chiffre ni lettre. Sous `digits = 0`, « -130a » était lu
   comme un mot et centré, dans la console comme dans les moteurs. La
   0.14.1 a le même défaut (reproduit sur le tag). Les deux sont
   remplacés par `.star_marked()`, qui reçoit le marqueur de chaque
   cellule (`struct$stars$markers`) et retire ce suffixe tel quel :
   lettres, lettres en exposant, chiffre, « + » et « † » s'alignent
   comme les étoiles. La console construit la vue typée avant d'aligner,
   pour en lire les marqueurs.
2. **Le séparateur de milliers est celui du style.** `.INT_RUN`
   acceptait six séparateurs, quel que soit le style. Sous `ci_sep =
   ","`, « [58,106] » était lu comme l'entier 58 106 et la ligne du
   dessous partait quatre caractères à gauche. `.int_run()` ne connaît
   que le séparateur du style en vigueur (`.style_big_mark()`), aucun
   par défaut. Un `big_mark` égal au caractère de `ci_sep` reste ambigu
   pour tout lecteur : laissé, sans avertissement.
3. **Excel ne signale plus le texte écrit exprès.** Vérifié dans
   Excel 16, piloté par COM : une cellule de texte qu'Excel sait lire
   comme un nombre porte l'indicateur « nombre stocké sous forme de
   texte ». `VALUE("(29.19)")` y vaut -29,19 : la conversion proposée
   change donc le signe d'une erreur type. Étaient touchés les erreurs
   types du dessous, les valeurs en notation scientifique, un modèle
   nommé « (1) », un niveau « 2020 » en en-tête et les en-têtes « 1 » à
   « 5 » de `table_battery()`. Les en-têtes sont déjà signalés dans la
   0.14.1 (reproduit sur le tag). Chaque écrivain Excel appelle
   `.xl_ignore_text_numbers()` une fois par feuille, juste avant
   d'enregistrer, sur la plage des cellules écrites. Les cellules
   restent du texte. La fonction d'openxlsx2 est exportée depuis sa
   version 1.5. Une version plus ancienne écrit le classeur comme avant,
   sans version minimale dans `DESCRIPTION` : masquer un triangle ne
   justifie pas d'imposer une mise à jour.

Un cas voisin est corrigé du même coup. Dans une colonne sans aucune
décimale, un marqueur d'un seul signe se plaçait dans la colonne des
unités des autres cellules.

Écarté : écrire l'erreur type du dessous comme un nombre qu'un format
affiche entre parenthèses. C'est un comportement nouveau, qui touche les
formats de toute la colonne et demande la valeur typée de la ligne du
dessous. Qui veut des nombres a `se_layout = "column"`. À proposer si un
utilisateur le demande.

L'effet de la règle de casse sur un libellé de bloc (« Logit: zero
hurdle, … ») reste tel quel, voir l'ADR de la casse. La question a été
posée à Amal avec celle du format de nombre. Sans réponse de sa part,
les deux recommandations sont gardées.

Taille : `R/` +254/−100 dans dix fichiers, dont une quarantaine de
lignes déplacées dans `render_regression_table()`. Tests : +393/−12.

Vérification, par exécution. Le main contre l'arbre du lot, cellule par
cellule, sur 44 cas : identique sous `stars = TRUE` pour dix-huit types
de tableaux, identique sous `big_mark` dans la console, tinytable, gt,
flextable et une pile. Les deux seules différences sont celles du cas
voisin. Un test épingle l'invariant dont dépend la lecture des
marqueurs, un marqueur par ligne du corps aligné, pour ces dix-huit
types. Scan de 31 classeurs dans Excel, toutes familles comprises :
aucune cellule signalée sans être ignorée. Lire la plage écrite coûte
0,6 s pour une feuille de 30 000 lignes.

Vu au passage et corrigé : un test de `table_continuous_lm` échouait au
hasard quand le nom du dossier temporaire de R contenait « CI ».

Commits : `f09f4609` (alignement), `fa7a60f7` (Excel), `ba961f40` (test
instable), `9c370977` (NEWS).

Barrière du 2026-12-11 sur `9c370977`, arbres inchangés du début à la
fin : suite de 354 fichiers sans échec ni erreur (62 353 attentes), check
fidèle à 0 erreur, 0 avertissement et 0 NOTE, fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
