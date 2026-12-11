# ADR 2026-12-10 — `excel_append` et `file` : ajouter à un classeur, écrire un fichier tinytable

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). Ce sont les
points 1 et 16g de la section B de `dev/_source/2026-12-09/plan_0.15.md`.

## Contexte

`word_append` (ADR du 2026-12-05) permet de réunir plusieurs tableaux
dans un document Word. Rien de tel n'existait pour Excel : chaque appel
remplaçait le classeur. Et pour obtenir un fichier `.html`, `.tex`,
`.typ` ou `.md`, il fallait demander l'objet tinytable puis appeler
`tinytable::save_tt()` soi-même.

## Décisions

- **`excel_append`**, sur toutes les fonctions qui écrivent un classeur.
  `FALSE` (défaut) remplace le fichier. `TRUE` ajoute le tableau au
  classeur de `excel_path`, sur une feuille nouvelle placée après les
  autres, et crée le fichier s'il n'existe pas. Le classeur est lu puis
  réécrit par openxlsx2.
- **Nom de feuille déjà pris** : suffixe « (2) », puis « (3) », le nom
  coupé pour tenir en 31 caractères. La comparaison ignore la casse,
  comme Excel.
- **Nom de feuille invalide** : erreur, avec ou sans ajout. Le nom doit
  être une chaîne de 1 à 31 caractères, sans `[ ] : * ? / \`, sans
  caractère de contrôle, sans apostrophe au début ni à la fin, différente
  de « History ». openxlsx2 1.31 écrit sinon un autre nom que celui
  demandé, sous un avertissement qui ne nomme ni l'argument ni le nom.
  Classes `spicy_invalid_sheet_name` et `spicy_invalid_input`.
- **`file`**, sur toutes les fonctions qui ont une sortie tinytable.
  L'extension donne le format, sans égard à la casse : `.html`, `.tex`,
  `.typ`, `.md`. `file` s'emploie avec `output = "default"` ou
  `"tinytable"`, une autre sortie est une erreur (`spicy_invalid_file`).
  Un fichier déjà là est remplacé, comme pour Word et Excel. Le `.md` est
  le Markdown Pandoc qu'un document tricoté reçoit, pas la grille de la
  console.
- **Page `.html` autonome** : la feuille de style et le script de
  tinytable sont dans le fichier (`theme_html(portable = TRUE)`). Sans
  cela la page les charge depuis un CDN, à une adresse qui ne porte pas
  de version, et ne s'ouvre pas hors ligne.
- **Contrôles avant le calcul** : chemin, `excel_append` ou
  `word_append`, nom de feuille et fichier impossible à écrire sont
  vérifiés à l'entrée de la fonction (`.check_output_files()`), puis de
  nouveau à l'écriture. Les tableaux de régression le faisaient déjà pour
  le chemin, les dix fonctions descriptives calculaient d'abord.
- **Fichier verrouillé ou en lecture seule** : erreur classée
  `spicy_file_locked` pour `excel_path`, `word_path` et `file`. Le
  message ne nomme Excel que pour un `.xlsx`.

## Ce que l'audit a changé

Un agent indépendant a audité le lot une fois intégré. Six corrections
en sont sorties, toutes faites :

- Un nom de feuille avec une tabulation ou un saut de ligne passait.
  openxlsx2 l'écrit avec une espace, la feuille arrive sous un nom que le
  contrôle des doublons ne voit pas, et le classeur a deux feuilles du
  même nom, qu'Excel répare à l'ouverture.
- Les fonctions descriptives refusaient un mauvais fichier après le
  calcul du tableau (3,6 s sur l'exemple de l'agent, 0,01 s maintenant).
- L'aide d'`excel_append` ne disait pas ce qui survit à l'ajout. Elle
  liste maintenant ce qui est gardé et dit que le fichier est réécrit.
- La page `.html` dépendait du CDN.
- Le message de verrou nommait Excel pour un fichier Word ou LaTeX.
- `word_path` ne passait pas par le contrôle du verrou.

Le premier commit du lot avait aussi laissé fuir des définitions de
liens dans trois pages d'aide (une paire de crochets dans un passage de
code du roxygen). Corrigé par `\code{}` dans la source, pages
régénérées, et un contrôle ajouté aux règles des agents.

## Laissé en l'état

Consigné en C.23 de `dev/points_ouverts_findings.md` : un nom de
31 caractères avec un emoji, un nom fait d'espaces, le nom de feuille par
défaut « Regression » partagé par `table_regression_uv()`,
`table_regression_outcomes()` et `table_stack()`, le refus d'un `.xlsm`,
un `.tex` jamais compilé dans les tests.

## Comportement publié qui change

Sans `excel_append`, quatre appels écrivaient une feuille en 0.14.1 et
sont maintenant refusés : `excel_sheet = "History"`, `excel_sheet = 1`,
un nom avec une tabulation, un nom avec un saut de ligne (exécuté par
l'agent d'audit sur le worktree de la v0.14.1). C'est dans les
« Breaking changes » de NEWS.

## Taille

| Point | Estimation du plan | Mesuré dans `R/` | Tests |
|---|---|---|---|
| 1, `excel_append` | environ 110 lignes | +445/−99 | +491 |
| 16g, `file` | 80 à 120 | +243/−21 | +336 |
| corrections de l'audit | | +183/−35 | +205 |

L'écart du point 1 vient du nombre de fonctions : l'argument, son
contrôle et son passage à l'écrivain se répètent dans chacune des
fonctions à sortie Excel (21 fichiers de `R/` touchés), et le contrôle
du nom de feuille n'était pas dans l'estimation. `DESCRIPTION` n'est pas
touchée.

## Vérification

Par moi :

- Relecture du diff `R/` des corrections.
- Sonde de la classe `[[:cntrl:]]` sous R 4.6.2, Windows, UTF-8. Elle
  attrape la tabulation, le saut de ligne, DEL, U+0085 et U+2028, pas
  l'espace insécable, le trait d'union conditionnel, les liants sans
  chasse, la marque d'ordre des octets ni un emoji. Un nom de feuille en
  persan ou avec un emoji n'est pas refusé à tort.
- `devtools::document()` sur le main réuni : seule `spicy-package.Rd`
  est réécrite, et la recherche des liens qui fuient ne rend rien.

Par les agents, pas par moi :

- Tests de l'agent du lot sur l'arbre des corrections (`CI=true`) :
  2 019 blocs, 16 829 attentes, 0 échec, 2 sauts. Les trois fichiers de
  rendu lancés sans `CI` : 0 échec, un saut (Chrome sans tête n'a pas
  démarré à temps pour le test PNG). Aucun cliché n'a bougé.
- Audit, sur un classeur de 7 feuilles : formules, styles, fusions,
  validations, mises en forme conditionnelles, image, graphique, tableau
  croisé dynamique et feuille masquée sont gardés après un ajout.
- Audit, sur les fonctions : 16 appels en anglais et en français
  écrivent leur feuille. `file` a écrit 64 fichiers, dont 17 `.typ` qui
  compilent. 17 classeurs et 4 documents Word sont identiques à l'octet
  près à ceux de la base quand les arguments nouveaux ne sont pas donnés.

Non vérifié :

- Un vrai verrou posé par Excel ou par Word. Les tests emploient un
  fichier en lecture seule.
- La page `.html` autonome sous un tinytable plus ancien que 0.19.0. Les
  NEWS de tinytable donnent `theme_html(portable = )` depuis 0.14.0 sans
  dire depuis quand la feuille de style et le script sont dans le
  fichier. `DESCRIPTION` ne déclare de minimum ni pour tinytable, ni
  pour flextable, officer ou openxlsx2 : à instruire avec le lot 2.

Commits sur le main : `77319732` (`excel_append`), `e685114e` (`file`),
`2f9d6b91` et `392b727a` (corrections de l'audit), `7720a618` (page
d'aide régénérée).

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
