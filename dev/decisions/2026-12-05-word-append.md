# ADR 2026-12-05 : `word_append`, plusieurs tableaux dans un fichier Word

**Statut** : mis en œuvre le 2026-12-05, branche `lot-multi-export`. L'idée vient de la veille de gtsummary et de flextable et a été validée par Amal le même jour. Les conventions ont été arrêtées sous délégation (« fais le choix le plus pro »).

## Contexte

`output = "word"` écrit un fichier par tableau. Un rapport en compte plusieurs et l'utilisateur les réunissait à la main dans Word. Quarto et R Markdown servent le tableau placé dans un texte. Il manquait le fichier qui ne contient que des tableaux, celui qu'une revue demande après la liste des références.

## Décisions

1. **Un argument, pas une fonction.** `word_append = FALSE`, logique, placé après `word_template` dans les douze fonctions qui écrivent un .docx. `table_regression_uv()` et `table_regression_outcomes()` le transmettent. Une fonction qui recevrait une liste de tableaux déjà construits ne peut pas écrire les tableaux descriptifs, dont l'objet ne garde pas le rendu : il lui faudrait un adaptateur par famille. Elle pourra s'ajouter plus tard sans rien casser.

2. **Le premier appel crée, les suivants ajoutent.** Sans `word_append`, le fichier est créé ou remplacé, si bien que relancer le script refait le fichier depuis le début. Avec `word_append = TRUE` sur un fichier qui n'existe pas, le fichier est créé, sans message.

3. **Chaque tableau ajouté commence sur une nouvelle page.** C'est la première des deux options de l'APA, 7e édition, section 7.6 : « The first option is to place all tables and figures on separate pages after the reference list (with each table on a separate page followed by each figure on a separate page). » La seconde option, le tableau dans le texte, suppose un document qui a du texte. Il n'y a pas d'option « même page » : l'argument reste logique et pourra accepter une chaîne plus tard. Qui veut rapprocher deux tableaux supprime le saut dans Word.

4. **Le gabarit se donne au premier appel.** `word_template` avec un ajout sur un fichier existant est ignoré et un avertissement `spicy_ignored_arg` le dit : un gabarit vaut pour le document entier.

5. **La numérotation reste celle de Word.** Chaque légende porte le champ `SEQ` que flextable écrit, marqué à recalculer et sans numéro en cache. La suite continue donc de suivre quand un tableau est déplacé ou supprimé. Aucun commutateur `\r` ne fige la séquence.

6. **Le saut de page est celui d'officer** (`officer::body_add_break()`) : un paragraphe sans style qui ne contient que le saut, suivi de la légende. C'est le plus petit moyen et celui qu'emploient les documents écrits avec officer.

7. **`word_append` est validé quand `output = "word"`**, comme `word_path`. Avec une autre sortie, il est ignoré avec l'avertissement de la famille.

8. **Excel : conçu, pas codé.** Une feuille par tableau, suffixe « (2) » quand le nom par défaut est pris, erreur quand un nom tapé est pris. Le classeur à plusieurs feuilles n'a pas été validé à part.

## Mise en œuvre

`.spicy_word_appends()` dit si l'appel ajoute. `.spicy_word_doc()` rend le document à remplir : le fichier relu suivi d'un saut de page, ou un document neuf, avec ou sans gabarit. `.spicy_save_docx()` et `output_word()` passent par lui. Sans gabarit ni ajout, l'écriture reste `flextable::save_as_docx()`, comme avant.

## Ce qui est établi

Par exécution :

- Le XML d'un tableau ajouté est celui du même tableau écrit seul, aux identifiants de révision près. Le premier tableau ne change pas après deux ajouts. Seuls `word/document.xml` et `docProps/core.xml` diffèrent entre le fichier d'avant et celui d'après.
- Un fichier de trois tableaux porte trois légendes, trois champs `SEQ` et deux sauts de page, aucun avant le premier tableau.
- Cinq tableaux de familles différentes : 15,1 s en cinq fichiers séparés, 20,1 s en un fichier avec quatre ajouts (médianes de trois passes). Le rapport de 1,32 vient de la relecture du fichier à chaque ajout. Mesuré un jour où la machine tournait 1,4 à 1,8 fois plus lentement que d'habitude.

Par lecture du XML d'un fichier de trois tableaux :

- Le paragraphe de saut est `<w:p><w:pPr/><w:r><w:br w:type="page"/></w:r></w:p>`.
- `word/settings.xml` porte `compatibilityMode` à 15 et pas `w:splitPgBreakAndParaMark`.

Pas établi : ce que Word affiche à l'ouverture (les numéros des légendes, une éventuelle ligne vide au-dessus d'une légende ajoutée). Selon le mode de compatibilité, Word peut reporter la marque du paragraphe de saut en tête de la page suivante. Les deux sources lues le 05.12 (la description de `splitPgBreakAndParaMark` dans ECMA-376 et un fil de msofficeforums.com) ne s'accordent pas sur le mode 15. Si la ligne vide apparaît, le remède est la propriété `pageBreakBefore` sur le paragraphe de légende, soit une quinzaine de lignes et xml2 en dépendance suggérée. Il se décide sur constat, fichier ouvert dans Word.

## Gardes

`tests/testthat/test-flextable_helpers.R` : les comptes de tableaux, de légendes, de champs et de sauts, le XML du tableau ajouté, le gabarit ignoré, les valeurs refusées, l'ajout par `table_regression_outcomes()`. `tests/testthat/test-family-parity.R` : la liste exacte des douze fonctions qui écrivent du Word, leur défaut `FALSE`, l'argument ignoré hors de `output = "word"`.
