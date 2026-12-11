# ADR 2026-12-10 — Poids des tableaux de criblage, outcomes de survie, bootstrap des colonnes RMST et différence de risque

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). Ce sont les
points 22 et 17 (première partie) de `dev/_source/2026-12-09/plan_0.15.md`.
Les décisions 6 et 7 viennent de l'audit indépendant du lot et des
constats de son agent.

## Contexte

`table_regression_uv()` et `table_regression_outcomes()` refusaient
`weights =` comme un argument inconnu. `table_regression_outcomes()`
n'ajustait que des `lm` et des `glm`. L'audit a ensuite montré deux
défauts de la version publiée dans les colonnes RMST et différence de
risque : un modèle pondéré y était traité sans ses poids, et le
bootstrap tirait des lignes indépendantes même quand l'inférence du
tableau était groupée.

## Décisions

1. **`weights`** (point 22). L'argument nomme une colonne numérique de
   `data`, comme `exposure` nomme la sienne (nom, chaîne, chaîne dans un
   objet, `all_of()`). Elle passe à chaque modèle par son nom, sort des
   sélections et compte dans `complete_cases`. Une colonne absente ou non
   numérique, plusieurs colonnes ou un vecteur de valeurs sont refusés
   avec ce qu'il faut écrire. Un poids nul sous `method = "coxph"` est
   refusé avant tout ajustement.
2. **Note des poids.** « Weights: w. » une fois pour le tableau. Dans
   `table_regression()`, les poids sont nommés sauf s'ils valent tous 1 :
   des poids tous égaux à une autre valeur changent l'information d'un
   glm ou d'un modèle de Cox.
3. **Outcomes de survie** (point 17, première partie).
   `method = "coxph"` reçoit les outcomes en liste nommée d'appels
   `Surv()`, écrite avec `list()` ou injectée par `!!`. Les noms sont les
   libellés des lignes. Chaque élément passe par les contrôles du
   criblage de Cox de `table_regression_uv()`. Sont refusés d'entrée un
   nom de la liste qui est aussi l'exposition ou une covariable, et un
   outcome sans événement dans les lignes utilisées.
4. **Avertissements.** Un avertissement de la fonction d'ajustement sort
   une fois par tableau, avec les modèles qui l'ont levé (classe
   `spicy_fit_warning`). Un `vcov` refusé nomme les modèles et la
   fonction.
5. **`n_events` d'un glm.** Les lignes de poids nul sortent des
   événements et des totaux, comme elles sortent de `nobs()`.
6. **Poids dans les colonnes RMST et différence de risque.** Les courbes
   standardisées sont moyennées avec les poids du modèle. Chaque réplicat
   réajuste avec les poids et avec la méthode des ex æquo du modèle. Une
   ligne dont le poids manque sort des données.
7. **Ce que tire un réplicat du bootstrap**, dans cet ordre :
   - Des clusters entiers quand l'inférence du tableau est groupée : un
     `cluster` sous un `vcov` robuste, ou les clusters du modèle
     (`cluster =`, terme `cluster()`, `id` d'un coxph). Chaque ligne
     garde son poids.
   - Des sujets, sous des poids entiers et la variance du modèle.
     `coxph()` et `survreg()` lisent alors les poids comme des effectifs
     (leur erreur type est celle des lignes répliquées), et le réplicat
     est une multinomiale de taille `sum(w)` et de probabilités
     `w / sum(w)`.
   - Des lignes dans les autres cas, chacune avec son poids fixe (poids
     non entiers, `robust = TRUE` sans cluster).

   Des poids tous égaux à 1 sont un modèle sans poids. Les poids ne sont
   jamais réestimés : l'incertitude de poids estimés au préalable n'est
   pas comptée, et l'aide le dit.

## Un cas laissé tel quel, dit dans l'aide

Pour un `survreg()` à poids non entiers, l'erreur type des coefficients
reste celle du modèle (survreg n'a pas de variance robuste d'office,
coxph en a une) et le bootstrap tire des lignes. Les deux ne lisent donc
pas les poids de la même façon. Une fraction de sujet ne se tire pas.

## Écarté

- Tirer des lignes dans tous les cas, comme la version publiée : faux
  sous cluster et sous poids d'effectifs.
- Tirer dans l'index des lignes répliquées (`sample.int(sum(w))`), ce
  qui rendrait le réplicat identique à celui des lignes répliquées à
  graine égale. La mémoire croît avec la somme des poids. La multinomiale
  a la même loi et ne dépend que du nombre de lignes.
- Un test statistique de 46 secondes dans la suite. Sept tests exacts le
  remplacent (9,9 s mesurées).

## Chiffres

Exécutés par les agents, sur `survival::mgus2` sauf mention :

- Poids ignorés en 0.14.1 : la différence de RMST d'un Cox pondéré vaut
  −10,171 (Efron) et −10,135 (Breslow, égale à celle des lignes
  répliquées), là où la 0.14.1 donnait −9,025 et −8,995. Son erreur type
  bootstrap ne dépendait ni des poids ni des ex æquo (1,76172 dans tous
  les cas).
- Poids d'effectifs, 1000 réplicats : erreur type de la différence de
  RMST 1,5253 par la multinomiale, 1,5161 sur les lignes répliquées,
  environ 2,0 par l'ancien tirage de lignes. Différence de risque :
  0,014556 contre 0,014500. Bruit de Monte-Carlo d'environ 2 % par
  estimation.
- Lecture des poids entiers : erreur type d'un coefficient 0,05231 pour
  coxph contre 0,05230 sur les lignes répliquées, 0,185206 des deux
  côtés pour survreg.
- `n_events` : 249/1175 devient 243/1145, pour un `nobs()` de 1145.

Exécuté par moi (`main_checks/boot_cluster_main.R` du scratchpad,
`survival::retinopathy`, `trt + risk`, cluster `id`, `tau` et `at_time`
à 48, 200 réplicats, graine 2026) :

| Tableau | 0.14.1 | main `e7742e48` |
|---|---|---|
| `cluster = "id"`, `vcov = "CR0"` : erreur type de la différence de RMST | 1,0312 | 0,8319 |
| même tableau, différence de risque | 0,03253 | 0,02640 |
| variance du modèle (tirage de lignes) | 1,0312 | 1,0312 |
| cluster du modèle, donné en vecteur libre | 1,0312 | 0,8319 |

En 0.14.1 le tableau groupé a l'erreur type du tableau non groupé : le
cluster était ignoré. Elle baisse ici parce que le traitement varie à
l'intérieur de chaque sujet (plan apparié).

## Taille

| Partie | Estimation du plan | Mesuré dans `R/` |
|---|---|---|
| 22, `weights` | 70 à 130 lignes | +156/−18 |
| 17, outcomes de survie | 200 à 250 | +208/−50 |
| corrections de l'audit (cinq commits) | | +447/−91 |
| bootstrap : clusters, sujets, lignes | | +165/−22, tests +273 |

## Vérification

Par les agents, pas par moi : 34 fichiers de tests sans échec après les
corrections de l'audit, puis 15 fichiers et 5 596 attentes sans échec,
erreur ni avertissement après le commit du bootstrap (`CI=true`, un
processus R par fichier). Aucun cliché n'a changé.

Par moi : relecture du diff `R/` du bootstrap et la sonde ci-dessus.

Laissé en l'état, consigné dans `dev/points_ouverts_findings.md` :

- C.22 : un `lm` pondéré garde « classical (OLS) » dans la note.
- C.24 : un `cluster` donné en vecteur de pleine longueur est refusé dès
  que le modèle a écarté une ligne.
- C.26 : les colonnes RMST et différence de risque refusent un modèle
  ajusté avec `subset =`, en 0.14.1 comme sur le main.
- Les strates : le bootstrap tire des lignes sans en tenir compte, chaque
  réajustement garde `strata()`. C'est le bootstrap usuel.

Commits sur le main : `e554ae70`, `8648d8f1`, `09ecc991`, `a127a3ce`,
`fc257e87`, `1ff33393`, `fae1bd06`, `e7742e48`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
