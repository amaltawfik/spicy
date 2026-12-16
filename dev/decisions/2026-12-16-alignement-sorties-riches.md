# ADR 2026-12-16 — Alignement des cellules dans les sorties riches, marques en exposant, en-têtes en bas

**Statut** : points 3, 4, 5 et 8 validés par Amal le 15 décembre 2026,
mise en œuvre décidée sous délégation, à relire. Un lot, un commit.

## Contexte

Les cellules des régressions étaient complétées par des espaces chiffres
(U+2007), y compris dans les délimiteurs (« (  1,60) », « [   −4;   2] »),
puis centrées. En police proportionnelle l'alignement décimal promis par
l'aide de `se_layout` n'était pas exact et le blanc dans la parenthèse se
voyait. Le lot des cellules du 14.12 avait relevé quatre défauts liés :
statistiques d'ajustement mal alignées entre elles, ligne du dessous
décalée dans Word (cas 08), tiret de la modalité de référence calé à
gauche en `inline`, repli de la colonne des libellés en Typst (Typst
avale les espaces chiffres de tête, la colonne s'élargit). Les marques de
significativité en lettres (« 0.21a ») restaient sur la ligne. Les
libellés d'une ligne étaient en haut de l'en-tête dans un tableau seul,
en bas dans une pile.

## Décisions

### 1. Le remplissage devient un fantôme, hors des délimiteurs (points 4 et 5)

`.pad_for_decimal_align()` garde son calcul. Sous `phantom = TRUE`
(appelé par les trois moteurs riches seulement), chaque caractère de
remplissage devient un fantôme du caractère que portent les autres
cellules à cette place, le plus fréquent. Le code est dans un fichier
nouveau, `R/cells_rich.R`.

- Une place remplie dans toutes les cellules disparaît si elle est en
  marge, et reste un espace chiffre visible si elle sépare deux
  statistiques (`inline`).
- Les fantômes situés dans une paire de délimiteurs en sortent : ceux qui
  suivent l'ouvrant passent devant lui, les autres après le fermant. La
  parenthèse et le crochet restent collés au nombre.
- Un tiret seul (référence, coefficient aliasé) se place sous le dernier
  chiffre avant la marque décimale des autres cellules, là où une colonne
  d'estimations le met déjà.
- Un trait d'union dans un fantôme prend le signe moins du style, comme
  les cellules (`.spicy_minus_sign()`).
- Écriture par moteur : `#hide[…]` en Typst, `\phantom{…}` en LaTeX,
  `<span style="visibility:hidden" aria-hidden="true">` en HTML. Une
  espace dans un fantôme devient insécable, sinon HTML et Typst la
  mangent.
- gt tricoté en Typst : Quarto lit le HTML de gt et jette le style des
  `span`, les fantômes s'affichaient (« 1264.63 »). La cellule passe en
  Typst brut dans un attribut `data-qmd`, que Quarto lit dans une
  cellule de tableau. La note de gt arrive à Quarto en markdown
  (`data-qmd-base64`), où un `span` HTML est perdu : l'exposant de la
  légende y est écrit en Typst brut (`` `#super[a];`{=typst} ``).
- gt en LaTeX laisse le signe moins au tricot (`.spicy_gt_latex_minus()`) ;
  le contenu d'un `\phantom{}` y passe aussi, sinon un fantôme à trait
  d'union serait plus étroit que le moins visible.
- flextable écrit le même texte dans toutes ses sorties : les fantômes y
  sont des espaces chiffres, mais placés hors des délimiteurs.
- Word (`output = "word"` et une flextable tricotée en docx) : un taquet
  décimal par groupe de cellules (`flextable::tab_settings()`), sans
  caractère de tabulation, le texte sans ses fantômes avant la marque
  décimale, cellules à gauche, taquet placé pour centrer les plus larges
  (largeurs mesurées par `flextable::dim_pretty()`), colonne élargie si
  besoin. Essais Word par COM sur cette machine : un taquet décimal seul,
  sans tabulation, aligne les nombres quelle que soit la largeur ; un
  espace chiffre en tête annule l'alignement ; un taquet atteint par une
  tabulation se comporte parfois comme un taquet gauche selon la largeur
  de la colonne. D'où la règle : un groupe qui tient plusieurs
  statistiques par cellule (`inline`) garde les espaces chiffres, aligné
  à gauche, comme le prototype du 14.12.
- La console ne change pas : elle ne passe pas par `phantom = TRUE`.

Pesée. La solution la plus petite, aligner à gauche partout (le
prototype, une cinquantaine de lignes), règle le trou dans la parenthèse
mais pas l'alignement décimal en police proportionnelle ni le repli
Typst. Le fantôme règle les quatre défauts dans gt, tinytable et Word. Le
coût : un fichier de 860 lignes environ, dont la moitié de commentaires,
et des marques privées (U+E000 à U+E003) qui circulent dans les cellules
entre la mise en forme et l'écriture. L'entretien tient dans un seul
fichier ; les moteurs n'appellent qu'un point d'entrée chacun.

### 2. Marques en lettres en exposant (point 3)

Une marque faite de lettres (`stars = c(a = 0.001, …)`) est en exposant
dans gt, tinytable (Typst, LaTeX, HTML), flextable et Word, légende de la
note comprise (« ᵃ p < .001 »). Son fantôme est en exposant lui aussi,
pour garder la largeur. Les marques en symboles restent sur la ligne. La
console, Excel, le markdown imprimé et le `data.frame` ne changent pas.
Markdown pour pandoc (tricot Word par tinytable) : `^a^`.

### 3. Libellés d'une ligne en bas de l'en-tête (point 8)

tinytable, gt et flextable mettent les libellés des colonnes sans
intervalle (« Variable », « B », « SE », « p ») sur la dernière ligne de
l'en-tête, la ligne « 95% CI » ne portant que son groupe. C'était déjà le
cas des piles. Dans gt, les colonnes sans groupe gardent un groupe d'une
colonne au libellé insécable, pour que la ligne du haut existe partout.

### 4. Aide de `se_layout`

Un paragraphe dit maintenant comment l'alignement est obtenu dans chaque
sortie riche, et ce qui reste approché : flextable hors Word (espaces
chiffres, larges comme un chiffre mais pas comme tout signe) et, dans
Word, une cellule à plusieurs statistiques.

### 5. Les tableaux descriptifs suivent les mêmes règles (16.12, suite)

Demande du coordinateur après la première remise : la décision 4-5 vaut
pour toutes les sorties riches et le point 8 dit « partout ». Un tableau
descriptif seul et le même tableau en panneau de `table_stack()`
doivent donner les mêmes cellules.

- `table_categorical()` (rendus one-way et by), `export_desc_table()`
  (qui écrit `table_continuous()`, `table_continuous_svy()`,
  `table_categorical_svy()`, `table_outcome()`, `table_outcome_svy()`,
  `table_battery()`, `table_battery_svy()` et `table_multiresponse()`)
  et `table_continuous_lm()` passent leurs cellules remplies par
  `.desc_cell_marks()` : chaque colonne numérique est un groupe, comme
  dans un panneau. tinytable, gt, flextable et Word écrivent ensuite les
  marques comme pour une régression. Excel, presse-papiers, console et
  `data.frame` ne changent pas.
- `freq()` et `cross_tab()` n'ont pas de sortie riche propre : rien à
  faire.
- En-têtes : une ligne de groupes ne porte plus que les groupes de
  plusieurs colonnes, et les libellés d'une ligne descendent sur la ligne
  du bas (`build_header_rows_from()`, `build_header_rows_lm()`, en-têtes
  de `table_categorical()`). Excel et presse-papiers, qui lisent les
  mêmes lignes d'en-tête, suivent. La console les mettait déjà en bas.
- Deux règles nouvelles de `.reg_phantom_cells()`, valables aussi pour
  les régressions : une cellule faite seulement de remplissage revient
  vide (elle sort alors des groupes Word), et une cellule dont le nombre
  suit un libellé (« g = 0.02 » à côté de « g = -0.14 ») reçoit son
  fantôme après le libellé. Un libellé finit par une espace et n'ouvre
  aucun délimiteur, pour que « t(407.24) = 0.12 » garde son fantôme en
  tête.

### 6. Word : une cellule à plusieurs statistiques sans blanc

Dans une cellule `inline` de Word (alignée à gauche, sans taquet), un
fantôme placé après le premier caractère visible tenait la place de ce
que portent les autres cellules, « *** » ou les chiffres d'une erreur
type plus large, et laissait un blanc visible (cas 29, « −0,91   (1,60) »).
Il est maintenant supprimé, sauf la dernière espace qu'il contient, qui
sépare la statistique suivante. Un fantôme en fin de cellule disparaît.
Les fantômes de tête restent des espaces chiffres, pour que les
estimations s'alignent sur leurs unités (`.spicy_ft_inline_text()`).

### 7. Les marques privées ne sortent pas du package

Les cellules portent les marques U+E000 à U+E003 jusqu'à l'écriture.
Un test balaie les chemins de sortie avec une recherche des points de
code privés (et de leurs entités XML) :

- console et `print()` ;
- `as.data.frame()`, `broom::tidy()`, `output = "data.frame"` et
  `"long"` ;
- presse-papiers (chaîne envoyée à `clipr`, simulé) ;
- `.docx` de `output = "word"` et `.xlsx` de `output = "excel"` ;
- tinytable : `print()` en markdown, `save_tt()` en markdown, HTML,
  LaTeX et Typst, et vers des fichiers `.html`, `.tex`, `.typ` et `.md`.
  Le `.docx` passe par le package pandoc, absent ici : il est testé
  seulement s'il est installé, et le markdown qu'il lit est déjà couvert ;
- gt : `as_raw_html()`, `as_latex()`, `as_rtf()`, `as_word()`,
  `extract_body()` et `gtsave()` en `.html`, `.tex`, `.rtf` et `.docx` ;
- flextable : données, morceaux de texte, `save_as_html()` et
  `save_as_docx()`.

Aucune marque n'est sortie, pour une régression, une pile, un
`table_continuous()` et un `table_categorical()`. Le test vérifie aussi
que `tt@data` porte bien des marques : sans elles, le balayage ne
prouverait rien.

### 8. Une ligne de niveau a le même retrait seule et en pile (16.12, troisième temps)

Avant, le retrait d'une ligne de niveau dépendait du chemin. Le tableau
descriptif seul préfixait son libellé de quatre espaces insécables et y
ajoutait un style (tinytable : `indent` plus 0,8 em en HTML, d'où un
double retrait en LaTeX ; flextable et Word : 14 pt). Le même tableau
dans une pile passait par le moteur des régressions : style seul
(tinytable : `indent` plus 1,4 em en HTML ; gt : `text-indent` de 20 px ;
flextable et Word : 20 pt). Dans Excel, la pile ajoutait le style
`indent` aux six espaces insécables du tableau seul.

Désormais un seul mécanisme par moteur, le même dans les deux chemins :

- tinytable : libellé nu, style `indent = 1` et `padding-left: 1.4em`
  en HTML (`.spicy_tt_level_indent()`) ;
- gt : quatre espaces insécables devant le libellé
  (`.spicy_gt_level_label()`), régressions comprises, parce que la sortie
  Typst de gt perd le `text-indent` (les niveaux d'une régression n'y
  étaient pas indentés) ;
- flextable et Word : 20 pt (`.SPICY_FT_LEVEL_PAD`) ;
- Excel : le libellé garde les espaces du tableau seul
  (`indent_text_excel_clipboard`), et la feuille de la pile ne leur
  ajoute plus de style. Une régression garde son style `indent`.

La pile n'ajoute pas de cran sous l'étiquette d'un panneau : les lignes
d'un panneau gardent le retrait de leur tableau seul.

### 9. En-tête intérieur d'un panneau : l'intervalle centré, les libellés en bas

Dans un panneau qui ouvre son propre en-tête, tinytable mettait
l'étiquette de l'intervalle (« 95% CI ») dans la première cellule de ses
bornes, alignée à gauche, faute de cellules fusionnées. Elle est
maintenant fusionnée et centrée sur ses bornes en HTML, LaTeX et Typst,
comme dans l'en-tête du tableau. Le markdown la garde dans la première
cellule, parce que l'écriture markdown de tinytable 0.19.0 casse les
bordures d'une cellule fusionnée. flextable et Word centrent aussi
l'étiquette fusionnée. Les libellés d'une ligne (OR, SE, p) descendent
sur la ligne des bornes, comme en tête de tableau (décision 3). gt ne
fusionne pas de cellules du corps : l'étiquette reste dans la première
cellule, soulignée sur les deux colonnes.

### 10. gt en Typst : les chiffres ne se coupent plus, les libellés gardent leurs mots

`.spicy_gt_typst_widths()` s'appliquait déjà aux tableaux descriptifs
(la limite écrite au deuxième temps se trompait sur ce point). La cause
est ailleurs : un descriptif large demande plus que la ligne (gt écrit en
12 pt avec des marges de cellule de 6 pt), et des parts proportionnelles
au texte serrent toutes les colonnes d'autant. Les chiffres débordent sans
dommage dans leurs marges. Les cellules qui peuvent se couper se coupent :
« g = » au-dessus de « 0.02 », « Fe-male ». Deux changements :

- les espaces d'une cellule à marques écrite en Typst brut sont
  insécables (`~`, `.cell_marks_qmd_typst()`) : elle ne se coupe pas
  après son libellé. Une boîte `#box[]` ne suffisait pas, Typst coupe
  à l'intérieur ;
- les deux caractères de marge ne comptent plus que pour une colonne de
  texte (alignée à gauche). Une colonne de chiffres, centrée, peut
  s'étendre sur ses marges, et le manque se répartit sur les chiffres
  au lieu des libellés.

### 11. Exposant des lettres dans la légende flextable en HTML

`output_flextable()` pose les lettres de significativité dans l'attribut
`spicy_letters`, et `.spicy_ft_html_postprocess()` met la légende en
exposant (`.cell_legend_sup(..., "html")`), à l'impression comme au
tricotage en HTML.

## Limites connues

- L'intervalle collé à ses crochets n'aligne plus sa seconde borne d'une
  ligne à l'autre : c'est la conséquence voulue de la décision 1.
- Une statistique d'ajustement de la même colonne peut atteindre la place
  du séparateur d'une cellule `inline` ; le séparateur devient alors un
  fantôme. Le rendu est juste, mais Word repère ces groupes par un
  délimiteur ouvrant après le premier caractère.
- `tt@data` d'une tinytable et `_data` d'un gt contiennent les marques
  privées jusqu'à l'écriture. Qui lit ces champs à la main les voit.
- gt ne fusionne pas de cellules du corps : dans l'en-tête intérieur
  d'un panneau, « 95% CI » reste dans la première cellule de ses bornes
  (décision 9).
- gt en Typst : un descriptif plus large que la ligne fait déborder ses
  chiffres dans les marges des cellules. Un libellé d'un seul mot plus
  long que sa part peut encore se couper (décision 10).

## Sources

Décisions d'Amal du 15.12. Rapport du lot des cellules du 14.12
(`dev/_source/2026-12-12/rapports/lot_cellules_1214.md`). Aides de
`flextable::tab_settings()`, `officer::fp_tab()` (position en pouces) et
`gt::fmt()` dans les versions installées (flextable 0.10.5, officer
0.7.9, gt 1.4.0, tinytable 0.19.0) ; attribut `data-qmd` de Quarto 1.11
vérifié par un rendu d'essai. Aucune norme typographique relue à la page
pour ce lot.
