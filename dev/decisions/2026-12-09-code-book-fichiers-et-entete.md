# ADR 2026-12-09 — `code_book()` : fichiers de données, empreinte, en-tête

**Statut** : API validée par Amal le 2026-12-09 sur la section A du plan
de la 0.15 (« 1 oui »), détails décidés sous délégation. Points 3 à 7,
11 et 12 de la liste des améliorations.

## Contexte

Amal a noté dix pistes pour `code_book()` le 2026-12-07 (section G de
`dev/points_ouverts_findings.md`). Ce lot en traite six. Le point 12 est
classé sans changement dans spicy. Les points 8 à 10 viennent plus tard.

## Décisions

- **`data_files`** : les chemins des fichiers de données que le codebook
  décrit. L'en-tête donne une ligne par fichier, avec son nom sans le
  dossier (qui montrerait l'arborescence de l'auteur), son format lu sur
  l'extension et sa taille. Les tailles vont par 1000 octets, avec une
  décimale : « 1.2 MB », « 1,2 Mo ». Un fichier absent est une erreur,
  deux fichiers de même nom aussi.
- **`checksum = FALSE`** : avec `TRUE`, l'empreinte SHA-256 de chaque
  fichier, sur sa propre ligne. Dans le PDF elle est en chasse fixe, à
  une taille qui garde ses 64 caractères sur une ligne. Avant R 4.5.0,
  qui n'a pas `tools::sha256sum()`, l'empreinte est un MD5 et la ligne
  le dit. `checksum = TRUE` sans `data_files` est une erreur.
- **`unweighted_note = TRUE`** : `FALSE` retire la phrase sur les
  effectifs non pondérés dans les trois sorties. Une chaîne la remplace
  et accepte le balisage des notes.
- **Titre du document**, dans les propriétés du PDF et du classeur :
  « Codebook – titre – sous-titre ». Le mot n'est pas répété quand le
  titre le contient.
- **Date** : la ligne « Date » devient « Generated on » (« Généré le »),
  en ISO dans la console et le classeur, en toutes lettres dans le PDF.
  La clé `row_date` devient `row_generated_on`.
- **Typographie française des notes** : faite en R par
  `code_book_typo_fr()`, et plus dans le gabarit Typst. Espace insécable
  devant « % » et dans les guillemets, à la place de l'espace tapée
  devant « : », fine insécable devant « ; », « ! » et « ? », une seule
  devant une suite de ces signes. Le code, les adresses web et les DOI
  gardent leurs caractères. `spicy_style(punct_space = "narrow")`
  s'applique. Les règles sont celles de la fiche
  `reference_norms_verified_2026-12-04`.
- **Avertissement de poppler** (point 12) : rien à changer dans spicy.
  Typst 0.15.1 écrit `/MarkInfo<</Marked true/Suspects false>>` et
  `pdfinfo` s'en plaint. Amal ne se souvient pas de l'outil qui avait
  refusé d'ouvrir le fichier. Un signalement à poppler reste possible.

## Ce qui reste

- Points 8 (`id`), 9 (intertitres `###` dans les notes) et 10
  (`groups`).
- Le repli MD5 n'est testé que par simulation, pas sous un R antérieur
  à 4.5.0.
- Deux cas de typographie laissés tels quels : deux espaces tapées après
  « « », une adresse web collée à « » ».

## Vérification

Barrière du 2026-12-09 sur `bd2ba850`, arbre inchangé du début à la fin.

- Suite complète : 8 117 blocs, 56 602 attentes, 0 échec, 0 erreur, 105
  blocs sautés. Les trois fichiers de rendu et les onze fichiers lancés
  hors CI pour Stan : 0 échec, 0 erreur.
- Check sans les packages suggérés (`_R_CHECK_DEPENDS_ONLY_`) : 0 erreur,
  0 avertissement, 0 note.
- Check fidèle à CRAN (`NOT_CRAN = "false"`, contrôles distants,
  manuel) : 0 erreur, 0 avertissement, 2 notes. L'identifiant ROR est
  dit « possibly invalid » alors que le registre le rend actif, comme
  aux barrières précédentes. L'exemple de `code_book()` a pris 5,44 s
  pour un seuil de 5 s.
- pkgdown, orthographe, sentinelle ASCII et air : rien à signaler.

La note sur l'exemple ne vient pas de ce lot. Mesure du même jour,
package chargé une fois : l'export Excel coûte 4,1 s au premier appel,
et 4,3 s sur `b904872e`, avant le lot. L'exemple était déjà au bord du
seuil. Correction dans un commit séparé : l'export Excel de l'exemple
passe sous `\donttest{}`.
