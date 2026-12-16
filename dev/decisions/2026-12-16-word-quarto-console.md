# ADR 2026-12-16 — Word, Quarto et console

**Statut** : décidé sous délégation le 2026-12-16, sur la liste validée
par Amal le 15.12 (points 6, 7, 9, 12, 14, 15, 22, plus la phrase des
tableaux plus hauts qu'une page et la note LaTeX en drapeau). À relire
par Amal.

## Contexte

Le contrôle visuel du 12.12 (`dev/_source/2026-12-12/reprise.md`,
section 3) a relevé dans les sorties Word, Quarto et console des choix
à montrer à Amal. Il les a tranchés le 15.12. Les images de ce lot sont
dans `dev/_source/2026-12-16/visual/word/` du dépôt principal.

## Décisions

### 6. Plus de police forcée dans flextable et Word

Le constructeur flextable de `table_regression()` (repris par les
outcomes, les piles et la sortie Word) posait Calibri sur tout le
tableau, sa légende et sa note, la note en 10 points. Les descriptifs ne
posaient rien et sortaient dans la police de flextable (Arial 11).
Maintenant aucun chemin ne pose de police ni de taille : tableau,
légende, note et libellé « Table 1 : » suivent
`flextable::set_flextable_defaults()`.

- La note du tableau HTML (le `div` de `print.spicy_flextable()`) prend
  la police et la taille des défauts au lieu de Calibri 0,875rem.
- Le libellé numéroté de la légende Word (`run_autonum()`) reçoit
  `fp_text_default()`. Avant, « Table 1: » était dans la police du style
  Word et le titre dans celle du tableau : deux polices sur une ligne.
- L'argument `props` des deux aides de légende, devenu sans appelant,
  est retiré.

Options pesées : garder Calibri pour les régressions et l'aligner sur
les descriptifs (deux polices publiées, aucune réglable) ; poser une
police spicy pour tous (même défaut, autre police imposée). Suivre les
défauts de flextable est le seul choix qui laisse la main à
l'utilisateur, et c'est le plus petit : −40 lignes dans
`R/regression_dispatch.R`.

Changement publié : la police des régressions, des outcomes et des piles
passe de Calibri à celle des défauts (Arial par défaut), la note de
10 à 11 points.

Vérifié : `set_flextable_defaults(font.family = "Times New Roman",
font.size = 9)`, puis régression, continu, catégoriel, outcomes et pile
dans un même .docx ouvert par Word (COM) : 651 balises de police, toutes
Times New Roman, toutes à 9 points (avant : 403 Calibri, 228 Times).
Images `before_tnr9_word_p*.png`, `after_tnr9_word_p*.png`.

### 14. Un plancher unique, flextable 0.9.10

`flextable (>= 0.9.10)` dans Suggests et `flextable = "0.9.10"` dans
`.SPICY_MIN_VERSIONS`. Toutes les portes flextable passaient déjà par
`.spicy_require("flextable", ...)` sans version : elles prennent
maintenant ce plancher (régression, descriptifs, piles, Word). La sortie
Word perd son plancher propre (0.9.1) et les deux replis devenus morts
(`paginate()` sous 0.9.1, `repeat_headers` sous 0.9.10) sont retirés.
Les `skip_if_not_installed("flextable")` des tests portent la version
(179 lignes, 50 fichiers), comme le veut AGENTS.md.

Pourquoi 0.9.10 : c'est la version qui apporte l'option
`repeat_headers` de `opts_word`, la plus récente dont le code dépend
(fiche du 12.12). En dessous, la pile Word répétait l'en-tête du premier
panneau. Un seul plancher pour toutes les sorties évite qu'un utilisateur
ait un tableau Word d'une famille et une erreur pour une autre.

### 7. La légende d'un `output = "flextable"` dans Quarto

flextable laisse la légende à Quarto en Word, Typst et LaTeX : sans
`tbl-cap`, le titre posé par `set_caption()` est perdu (vérifié en
docx, Typst et PDF), et il reste en HTML. `knit_print.spicy_flextable()`
écrit maintenant le titre lui-même, au-dessus du tableau, quand le bloc
n'a pas de `tbl-cap` :

- Word : un paragraphe brut au style « Table Caption », gardé avec le
  tableau, dans la police et la taille de la légende flextable ;
- Typst : un bloc, même police et taille ;
- LaTeX : un paragraphe suivi de `\nopagebreak`.

Dans les trois formats, la légende prend l'alignement du tableau
(`ft$properties$align`, centré par les défauts de flextable).

La légende n'est pas numérotée : le numéro est celui de Quarto, donné à
un bloc étiqueté `tbl-`. Un bloc étiqueté sans `tbl-cap` donne
« Table 1 » (Quarto) puis le titre de spicy, à l'image
(`after_docx_lab_word_p1.png`). Avec `tbl-cap`, la légende de Quarto
remplace le titre partout, HTML compris, où les deux s'affichaient
l'une sous l'autre.

Écarté : `sticky: true` en Typst, qui garderait la légende sur la page
du tableau. L'argument est arrivé avec Typst 0.12 (Quarto 1.6), un Typst
plus ancien refuse le document entier, et Quarto ne passe à knitr que
son numéro de version majeur (`quarto.version` vaut 1, vérifié). Une
légende peut donc rester seule en bas de page en Typst.

**Le .docx que Word refuse** (`visual/v2/P1c_plainft_cap.docx`, et
`P1b_ft_cap.docx`, le même cas pour un tableau spicy). Cause trouvée en
ouvrant le XML et en le réparant à la main : Quarto place un bloc
étiqueté ou légendé dans un tableau Word d'une cellule, la légende puis
le contenu du bloc dans la cellule. Le contenu est le tableau de
flextable, un bloc brut `{=openxml}`, et la cellule se termine par
`</w:tbl>`. Word exige qu'une cellule finisse par un paragraphe.
Insérer `<w:p/>` avant `</w:tc>` suffit : Word ouvre le fichier. Retirer
le second `<w:pPr>` du paragraphe de légende (autre anomalie du même
fichier) ne suffit pas, et le .docx tinytable porte la même anomalie et
s'ouvre. spicy ajoute donc, dans un bloc légendé ou étiqueté `tbl-`, un
paragraphe vide d'un point après le tableau. Vérifié par Word (COM) :
les documents sans légende, avec `tbl-cap`, avec étiquette seule
s'ouvrent ; avant, celui avec `tbl-cap` était refusé.

Défaut amont, décrit pour Amal (pas de signalement envoyé) : flextable
0.10.5 sous Quarto 1.11.9, sortie docx, bloc avec `label: tbl-…` et
`tbl-cap`. Le tableau brut est le dernier élément de la cellule que
Quarto écrit, et le document est déclaré endommagé par Word. Le
correctif peut venir de flextable (ajouter un paragraphe après le
tableau quand `quarto = TRUE` en docx) ou de Quarto (terminer la cellule
de la figure par un paragraphe quel que soit son contenu). pandoc ne
peut pas le faire, le bloc brut lui est opaque.

### 9. Le zéro initial du style jama

Règle lue à la page : *AMA Manual of Style*, 11e édition (2020),
section 18.7.1 « Decimals », p. 971 (page 994 du PDF du magasin,
`AmericanMedicalAssociation_2020_AmaManualStyleGuide.pdf`) :

> Place a zero before the decimal point in numbers less than 1, except
> when expressing the 3 values related to probability: P, α, and β.
> […] (Although other statistical values also may never equal 1, their
> use is less frequent, and to simplify usage, the zero before the
> decimal point is included.) P = .16 […] But: κ = 0.87

La section 17.4.2 (p. 930) le redit (« certain statistical values,
such as α levels and P values, should be reported without the use of 0
before the decimal marker »).

spicy appliquait au style jama la règle d'APA (Publication Manual,
7e édition, section 6.36 : pas de zéro pour toute statistique qui ne
peut dépasser 1, corrélations et proportions comprises) : la mesure
d'association et son intervalle sortaient « .01 [.00, .07] ». Sous jama,
seule la valeur p perd son zéro. La mesure d'association, ses bornes et
la probabilité de direction le gardent : « 0.01 [0.00, 0.07] », en
français « 0,01 [0,00; 0,07] », et p reste « .71 » / « ,71 ». Le
défaut APA ne change pas.

Mécanisme : un champ `zero_rule = "ama"` dans le registre de jama, porté
par la provenance du thème comme `abbrev_rule`, et deux aides,
`.style_bounded_leading_zero()` et `.style_bounded_style_token()`, lues
là où ces colonnes prenaient la règle de p (contrat typé des
catégoriels, cellule console de l'association, jeton `pd`). Option
écartée : un levier public de `spicy_style()` pour le zéro des
statistiques bornées. Personne ne l'a demandé et la règle ne vaut que
pour un thème.

Changement publié (jama existe dans la 0.14.1).

### Légende alignée sur le tableau (complément du 2026-12-16)

Décision d'Amal, transmise par le coordinateur : la légende posée par
spicy suit l'alignement du tableau. Avant, elle était au bord gauche
au-dessus d'un tableau centré. Pour `output = "word"`,
`.spicy_ft_word_caption()` passe `align_with_table = TRUE`, que
flextable lit à l'écriture. La sortie Word ne force plus non plus
`align = "center"` dans `body_add_flextable()` (`output_word()` et la
voie d'ajout des descriptifs) : le tableau garde l'alignement de
`set_flextable_defaults(table_align = )`, centré par défaut, comme
`save_as_docx()` le faisait déjà. Sans cela, `table_align = "left"`
aurait laissé un tableau centré sous une légende à gauche. Dans Quarto,
la légende docx, Typst et LaTeX prend `ft$properties$align`. Vérifié
par Word (COM) pour les deux chemins (`capal_word_before_p1.png`,
`capal_word_after_p1.png`, `capal_quarto_before_p1.png`,
`capal_quarto_after_p1.png`), puis en Typst et en PDF
(`capal_typst_after_p1.png`, `capal_pdf_after_p1.png`). Avec
`table_align = "left"`, tableau et légende partent à gauche (test).

La légende HTML garde `align_with_table = FALSE` : en HTML, elle est la
`<caption>` du tableau et s'aligne déjà sur son bord gauche.

### 12. La console dans un document LaTeX

L'impression par défaut d'un objet spicy dans Quarto reste le tableau
console. En sortie LaTeX (`knitr::is_latex_output()` pendant un
tricotage), `build_ascii_table()` remplace les cinq glyphes de filet par
`-`, `|` et `+`, un caractère pour un, ce qui garde l'alignement. La
console et les autres formats ne changent pas. Vérifié en PDF
(`c12_before_p1.png`, `c12_after_p1.png`).

Complément du 2026-12-16 : les autres glyphes. spicy n'avait pas de
repli ASCII pour la console (ni option, ni test de la locale). La liste
des caractères absents de Latin Modern Mono, la police à chasse fixe du
PDF de Quarto (lualatex), vient du journal LaTeX d'un rendu qui les
contient tous : les lettres grecques minuscules (α β γ δ ε ζ η θ λ ρ σ τ
φ χ ω), ≤, ≥, l'espace chiffre, l'espace fine et l'espace insécable
étroite. Δ, ², ³, ¹, −, ×, ±, les lettres accentuées et les tirets sont
dans la police et restent. Sous LaTeX seulement, ces glyphes s'écrivent
en ASCII (`phi`, `eta²`, `chi²`, `<=`, une espace) avant que les
colonnes soient mesurées, dans `build_ascii_table()` (ce qui couvre
`code_book()`) et dans `spicy_print_table()` avant la coupe par
largeur, titre et note compris. Le tableau reste aligné. Vérifié en
PDF : le journal ne signale plus aucun caractère manquant (avant : ε,
η, φ, χ et les filets) ; images `glyph_before_p*.png`,
`glyph_after_p*.png`.

### 15. Coupe d'un groupe de colonnes trop large

Dans une pile, les groupes de colonnes qui se chevauchent sont fusionnés
en une unité (`ascii_split_units()`). Une unité trop large pour la
console se coupait en colonnes isolées, ce qui pouvait séparer LL de UL.
Elle se coupe maintenant d'abord entre ses groupes d'origine, là où
aucun groupe n'enjambe la coupe ; un morceau encore trop large se coupe
à l'intérieur de ses groupes, l'intervalle gardé entier ; un intervalle
seul trop large se coupe en colonnes (`ascii_unit_pieces()`). Un
intervalle est un groupe dont les deux colonnes portent les en-têtes de
borne de la langue (`header_ci_ll`, `header_ci_ul`), lus dans la ligne
d'en-tête de son panneau (`ascii_split_parts()`). Vérifié à 45, 38 et
30 colonnes : à 45, LL et UL restent ensemble et le groupe Total se
coupe ; à 38 et 30, l'intervalle seul dépasse et se coupe.

### 22 et phrase des tableaux longs

Une phrase dans l'aide de `output` (table_regression, table_categorical,
table_continuous, table_continuous_lm, et les fonctions qui en
héritent) : la sortie Word de gt ne garde pas la mise en page, pour un
.docx utiliser `"word"`, ou `"flextable"` tricoté en Word. Une phrase sur
la légende Quarto d'un `"flextable"` dans la section « Output formats »
de `table_regression()`.

La phrase du lot des cellules sur les tableaux plus hauts qu'une page
est insérée dans la même section, après celle du repli Typst. Noms
d'options vérifiés contre tinytable 0.19.0 installé :
`tinytable_typst_multipage` (défaut FALSE, `theme_typst()`),
`tinytable_latex_multipage` (FALSE) et `tinytable_latex_rowhead` (0,
`theme_latex()`).

### Note LaTeX en drapeau

La note tinytable LaTeX (`.spicy_tt_note_latex()`) et la note gt LaTeX
(minipage, `.spicy_gt_latex_layout()`) commencent par `\raggedright`,
`\hyphenpenalty=10000` et `\exhyphenpenalty=10000`. Les réglages se
lisent à la fin du paragraphe, d'où le `\endgraf` final. Sous
`options(spicy.note_style = "none")`, qui demande de ne pas toucher à la
note, tinytable la compose seul, comme avant. Vérifié en
PDF (`n_before_p1.png`, `n_after_p1.png`) : la note gt n'étire plus ses
espaces, la note tinytable va à la ligne sans couper de mot.

### Troisième temps : moins de flextable en PDF, note de la console

**Moins.** flextable écrit le U+2212 des cellules tel quel, et
`.spicy_latex_unicode()` le mettait en mode mathématique. Le moins de la
police mathématique fait 7,78 pt à 10 pt, un chiffre 5 pt (Latin Modern)
ou 5,56 pt (Arial). Il paraissait un tiret long à côté de l'Arial de
flextable, plus large que le chiffre que les fantômes de l'alignement
décimal lui réservent (`\hphantom{0}`). Sous LaTeX,
`knit_print.spicy_flextable()` le remplace par le moins de la police de
la cellule, mis à la largeur de son zéro :
`\resizebox{\fontcharwd\font`0}{\height}{\textminus}`. graphicx est
déclaré par `rmarkdown::latex_dependency()`, comme pour gt. Écartés : le
`\textminus` seul (7,78 pt en Latin Modern, trop large) et une boîte de
la largeur d'un chiffre sans mise à l'échelle (le signe déborde sur le
chiffre). gt et tinytable ne changent pas. Vérifié par Quarto (pdflatex,
xelatex, lualatex) et R Markdown (pdflatex, lualatex). Images
`minus_before_ft_*`, `minus_after_ft_*`.

**Note.** La console écrit la note sur une ligne. Le bloc verbatim d'un
PDF Quarto tient 77,7 caractères (`\linewidth` 446,76 pt, caractère de
5,75 pt) et ne coupe pas. knitr imprime à `width = 80`. Sous LaTeX
seulement, `spicy_print_table()` coupe la note à la largeur du tableau,
au plus `width` (`.ascii_latex_note()`). Le corps du tableau, écrit
jusqu'à 80 caractères, peut dépasser de 2,3 caractères : laissé. Images
`note_before_p1.png`, `note_after_p1.png`.

## Taille

`R/` : 13 fichiers, +512 / −125 (dont la documentation
roxygen). Tests : un fichier nouveau (`test-word_quarto_console.R`, 17
blocs, 105 attentes), une attente changée dans `test-abort.R`, les chaînes de note
LaTeX de deux fichiers tinytable, un instantané (φ sous jama), 179
gardes de version dans 50 fichiers.
