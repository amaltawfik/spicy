# ADR 2026-12-10 — Versions minimales des dépendances vérifiées à l'exécution

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est le point 2
de `dev/_source/2026-12-09/plan_0.15.md`.

## Contexte

La DESCRIPTION déclare des versions minimales dans Suggests
(`lme4 (>= 1.1-35)`, `marginaleffects (>= 0.29.0)`…). R vérifie celles
d'Imports à l'installation et jamais celles de Suggests. Les gardes du
package testaient la présence du package, pas sa version, sauf pour
survey et pour le sandwich de glmmTMB.

Sonde de l'agent du lot, lme4 et marginaleffects simulés en 0.0.1 :
`table_regression()` d'un lmer et la colonne AME d'un glm partaient sans
aucun contrôle. Avec une vraie version ancienne, l'erreur serait venue de
plus loin, sans nommer ni la version ni le remède.

## Décisions

1. **Une seule porte**, `.spicy_require(pkg, what, min, info, class)`
   (`R/abort.R`) : présence, puis version. La version lue est celle de
   l'espace de noms chargé, celle du code qui tourne.
2. **Une table des planchers**, `.SPICY_MIN_VERSIONS` (`R/globals.R`),
   source unique pour le code. Un test de contrat lit la DESCRIPTION et
   échoue dès que l'une change sans l'autre.
3. **Classe nouvelle** `spicy_outdated_pkg`, fille de
   `spicy_missing_pkg`. Le refus d'un survey trop ancien quitte
   `spicy_unsupported` pour cette classe. C'est un comportement publié :
   NEWS le dit.
4. **Une forme de message.** Package absent : « A mixed-effects fit
   requires the 'lme4' package. », puis la commande d'installation et le
   plancher. Package trop ancien : « A mixed-effects fit requires lme4
   >= 1.1-35; 0.0.1 is installed. », puis la commande de mise à jour.
   Les vingt-cinq textes « Cannot extract a regression frame… » et les
   « Install package 'X'. » prennent cette forme.
5. **Trop ancien n'est pas absent.** Là où un package absent donne un
   repli voulu (colonne AME non calculée, R² de Nakagawa laissé vide),
   un package trop ancien donne une erreur. L'absence est l'état normal
   d'un package suggéré. Une version trop ancienne donnerait un échec
   obscur ou un résultat faux, et la mise à jour tient en une commande.
6. **Un plancher propre à une fonctionnalité se pose à son appel**, pas
   dans la DESCRIPTION : glmmTMB 1.1.15 pour le sandwich (déjà en
   place), flextable 0.9.1 pour `paginate()` (sortie Word de
   `table_regression()`), officer 0.4.0 pour `fp_text_lite()` (note de
   `table_continuous_lm()`), officer 0.7.7 pour `word_append` sur un
   fichier existant, openxlsx2 1.1 pour `wb_set_properties()` (codebook
   Excel).
7. **Un seul plancher nouveau dans la DESCRIPTION** :
   `tinytable (>= 0.17.0)`. Tout tableau tinytable du package passe par
   `.spicy_tt_bare()`, dont les étapes sont étiquetées par format de
   sortie, mécanisme arrivé avec cette version.
8. **openxlsx2 et `na`.** La 1.23 a remplacé `na.strings` par `na`.
   L'ancien nom ne tient plus que par une ligne de compatibilité
   d'openxlsx2, et sa disparition ferait écrire des « #N/A » sans
   erreur. `.xl_na_null()` passe l'argument sous le nom que la version
   installée connaît. Le codebook passait l'ancien nom et les tableaux
   le nouveau : les deux passent maintenant par le helper.

Les planchers nouveaux ne retirent aucune configuration qui marche : en
dessous, l'appel du package échoue déjà. `word_append` est nouveau dans
la 0.15, son plancher ne retire rien non plus.

## Écarté

- Prendre pour plancher la version sous laquelle les tests tournent
  (tinytable 0.19.0). Ce serait refuser des versions qui marchent
  peut-être.
- Vérifier les planchers en installant d'anciennes versions : aucune
  installation sans l'accord d'Amal. Ils viennent des NEWS des packages,
  lus par R, et ne sont pas vérifiés par exécution.
- Avertir au lieu d'arrêter quand le package trop ancien ne sert qu'à une
  ligne affichée par défaut. Deux comportements pour un même constat.
- Passer à `na` et poser le plancher d'openxlsx2 à 1.23 : une seule voie
  de code, mais une mise à jour imposée à qui exporte déjà vers Excel.
- Remplacer `start_row` et `start_col` de `wb_add_data()` par `dims`. Ils
  sont dépréciés depuis la 0.8 et restent des arguments de la 1.31, sans
  avertissement. Noté dans les points ouverts.

## Preuves

Lu dans les NEWS (agent du lot, `utils::news()`) :

- tinytable 0.17.0 : `style_tt()` reçoit l'argument `output`.
- flextable 0.9.1 : « Support for Word and RTF pagination with function
  paginate() ».
- officer 0.7.7 : « headers and footers no longer disappear from even
  pages when a document is opened with read_docx() and saved again ».
- openxlsx2 1.23 : « The argument na replaces na.strings and na.numbers
  in read and write functions ». 1.1 : `wb_set_properties()`.

Exécuté par l'agent sous openxlsx2 1.31 : `na.strings = NULL` et
`na = NULL` écrivent la même ligne sans cellule (`<row r="3"/>`). Le
défaut écrit une cellule d'erreur `#N/A`. Les classeurs de `code_book()`
et de `table_categorical()` n'en contiennent aucune.

## Taille

| Partie | Estimation du plan | Mesuré |
|---|---|---|
| helper, table, migration des gardes | `R/` +65/−150 | `R/` +264/−747, tests +176 |
| planchers à l'appel, tinytable | | 19 fichiers, +125/−19 |
| openxlsx2 | | 5 fichiers, +65/−5 |

Le premier commit retire 483 lignes de `R/` : vingt-six gardes et une
trentaine de contrôles directs passent par la porte commune.

## Vérification

Par l'agent : 56 fichiers de tests après le premier commit (10 384
attentes, trois tests corrigés qui attendaient l'ancien texte), 26
fichiers après le second (13 633 attentes) et les trois fichiers de
rendu hors CI, 11 fichiers après le troisième, sans échec.

Par moi : lecture de la porte, de la table, des gardes migrées de quatre
fichiers et des deux commits suivants. Trois passes sur l'arbre
fusionné, un processus R par fichier, `CI=true` : 25 fichiers (7 596
attentes), 7 fichiers (5 591) et 6 fichiers (2 434), sans échec ni
cliché modifié.

Non vérifié : aucun plancher n'a été essayé sous une version ancienne.
La branche de `.xl_na_null()` pour openxlsx2 avant la 1.23 n'a tourné
que sous une version simulée.

Commits sur le main : `f94fe33e`, `91145011`, `f0478cda`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
