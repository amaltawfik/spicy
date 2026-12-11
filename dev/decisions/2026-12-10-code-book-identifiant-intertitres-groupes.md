# ADR 2026-12-10 — `code_book()` : identifiant, intertitres de note, groupes de variables

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). Ce sont les
points 8, 9 et 10 de la section A de `dev/_source/2026-12-09/plan_0.15.md`,
qu'il a validée le même jour. Les points 3 à 7 et 11 sont dans l'ADR du
2026-12-09 sur les fichiers et l'en-tête.

## Contexte

Trois des pistes d'Amal du 07.12 pour le codebook d'enquête : dire quelle
colonne identifie une ligne et le vérifier, structurer les notes d'un
long codebook, regrouper les variables par bloc du questionnaire.

## Décisions

- **`id`** (point 8). Une ou plusieurs colonnes, par tidyselect, clé
  composée admise. `code_book()` s'arrête quand une valeur manque,
  manquants déclarés compris, ou quand une combinaison se répète. Le
  message nomme les lignes. Classes `spicy_id_missing` et
  `spicy_id_duplicated`, signalées avec `spicy_invalid_data`. Les trois
  sorties nomment l'identifiant (« Identifier: hhid + pid ») et la fiche
  de la variable le marque. L'argument vient après `...`, comme les
  autres arguments nommés de la fonction.
- **Intertitres de note** (point 9). Une note qui commence par `"### "`
  est un intertitre : gras en console et dans l'Excel, titre de niveau 3
  dans le PDF, hors du plan et des signets pour ne pas les encombrer.
- **`groups`** (point 10). Liste nommée de sélecteurs tidyselect.
  - Les variables suivent l'ordre des groupes. Celles d'aucun groupe
    vont à la fin, dans leur ordre, sous « Other variables » / « Autres
    variables ». L'identifiant ne reçoit aucun traitement à part.
  - Console et liste du PDF : un intertitre par groupe.
  - Index du PDF : il est alphabétique, donc une colonne « Group », vide
    hors groupe, et pas d'intertitre.
  - Signets du PDF : les fiches se rangent sous leur groupe (groupe,
    puis variables). Huit lignes de gabarit, par un titre invisible.
    Sans `groups`, la structure du PDF ne change pas.
  - Excel : une colonne « Group », sans ligne d'intertitre, qui
    casserait le filtre.
  - Objet : `variables` a une colonne `group`, toujours présente, `NA`
    hors groupe. Un schéma fixe vaut mieux qu'une colonne qui dépend
    d'un argument.
  - Erreurs classées `spicy_bad_groups` : liste non nommée ou vide, nom
    vide ou répété, groupe vide, variable dans deux groupes, nom égal au
    titre des variables sans groupe.

## Écarté

- Des intertitres dans l'index : il est alphabétique.
- L'identifiant placé d'office en tête : `groups` permet de le faire, et
  une règle de plus pour un seul cas ne se justifie pas.
- Le nom du groupe imprimé sur chaque fiche : les signets et la liste le
  donnent déjà.

## Taille

| Point | Estimation du plan | Mesuré dans `R/` | Gabarit | Tests |
|---|---|---|---|---|
| 8, `id` | environ 30 lignes | 226 | 12 | 274 |
| 9, intertitres | environ 20, gabarit 5 | 68 | 15 | 134 |
| 10, `groups` | 80 à 110, gabarit 30 à 40 | 189 | 45 | 241 |

L'écart du point 8 vient de la validation : la fonction qui contrôle
l'identifiant fait 130 lignes à elle seule, parce qu'elle nomme les
lignes fautives et traite les manquants déclarés et les clés composées.
Amal a écrit le 10.12 que la taille estimée n'est pas un plafond pour
une fonctionnalité du plan (« on veut le code le plus robuste »).
`DESCRIPTION` n'est pas touchée.

## Vérification

Tests lancés par l'agent du lot, pas par moi, sur l'arbre de sa branche
(`CI=true NOT_CRAN=true`, un processus R par fichier) : douze fichiers,
8 369 attentes, 0 échec après acceptation de deux instantanés relus
ligne à ligne (`code_book-typst.md`, `i18n.md`). La compilation Quarto a
tourné. Un codebook groupé de 47 variables a été compilé en anglais et
en français, relu par `pdftools` et par une image de la page d'index.
Deux défauts vus à ce rendu ont été corrigés avant le commit : la
colonne « Group » écrasait les noms de variables dans l'index sur deux
colonnes, et les titres de groupe de la liste étaient alignés à droite.

Non vérifié : un nom de groupe très long à côté de noms de variables
proches de 40 caractères, dans l'index sur deux colonnes.

Commits sur le main : `4d71ef9f` (`id`), `af1a436e` (intertitres),
`e865d4be` (`groups`).

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
