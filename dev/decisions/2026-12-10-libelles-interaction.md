# ADR 2026-12-10 — Libellés et en-têtes des interactions dans `table_regression()`

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est le point
14 de `dev/_source/2026-12-09/plan_0.15.md`.

## Contexte

Dans la 0.14.1, la ligne d'une interaction porte le nom du coefficient,
`hp:ammanual`, même sous `labels = TRUE`, alors que les autres lignes du
tableau prennent leur libellé. Vérifié par exécution sur le code publié
(`main_checks/probe_news_l14.R` du scratchpad, contre l'arbre de la
0.14.1).

## Décisions

1. **Le nom de la ligne vient de ses parties.** Chaque variable par son
   libellé sous `labels = TRUE` et par son nom sinon, chaque niveau de
   facteur comme sur sa propre ligne, joints par le signe de
   multiplication : « Horsepower × manual ». Le séparateur est la clé
   `label_interaction_sep` de `spicy_labels()`. C'est un texte libre,
   espaces ordinaires par défaut.
2. **Une interaction se reconnaît à l'ordre de son terme** dans
   `terms()`, jamais à un deux-points dans un nom de coefficient.
3. **Toute interaction où entre un facteur ouvre un en-tête**, même à
   une ligne. Une variable logique ou caractère compte comme un facteur.
   L'en-tête nomme le terme (« hp × am: ») et porte les valeurs du terme
   entier : test partiel F ou khi-deux, taille d'effet partielle. Chaque
   coefficient est une ligne dessous. Une interaction de variables
   numériques reste une ligne sans en-tête. Un terme matriciel
   (`poly(hp, 2):wt`) garde l'en-tête qu'il avait.
4. **Libellés donnés par l'utilisateur.** Un libellé donné au terme
   nomme l'en-tête. Il nomme la ligne quand l'interaction n'en a qu'une
   sans en-tête (variables numériques, ou `factor_layout = "flat"`). Un
   libellé donné à la ligne gagne pour cette ligne.
5. **Les noms machine ne changent pas.** `keep`, `drop`, `order`,
   `inline()`, `tidy()` et `output = "long"` lisent les noms de
   coefficients. `order` déplace un bloc entier. Dans `as.data.frame()`
   et `as_structured()`, `variable` vaut le terme (`"hp:am"`) et `level`
   le nom du coefficient.
6. **Ordre des niveaux entre modèles.** L'ordre de chaque modèle est lu
   à part, puis les ordres sont fusionnés. Celui du premier modèle fait
   foi. Une ligne qu'il n'a pas se place juste avant la première ligne
   déjà placée qui la suit dans son propre modèle, à défaut juste après
   la dernière qui la précède, sinon en fin. Le suivant passe d'abord
   parce que la ligne de référence précède chaque niveau : chercher
   d'abord le précédent accrochait le niveau à la référence. Ce point
   corrige un défaut publié : les niveaux d'un facteur changeaient
   d'ordre quand un modèle du tableau en avait perdu un.
7. **Laissés avec leurs noms bruts** : les interactions d'un ajustement
   brms, d'un terme `i()` de fixest, de `rcs()` de rms et des modèles de
   sélection. L'aide le dit.
   Mise à jour du 2026-12-23 : les interactions d'un ajustement brms
   prennent les libellés de `lm()`. brms 2.24.1 tire les noms de ses
   coefficients de `model.matrix()` par une suite fixe de remplacements
   et refuse un modèle où deux noms se confondraient (vérifié sur un
   ajustement `y ~ x * dose + dose * sex`).

## Écarté

- **Une ligne par interaction, sans en-tête**, sous la forme
  « smoker [Yes] × diabetic [Yes] » (convention de sjPlot, citée de
  mémoire, non relue à la source). L'en-tête donne une place au test du
  terme, comme pour un facteur, et une interaction à deux niveaux se lit
  comme une interaction à quatre. Le prix : une ligne de plus par
  interaction à un seul coefficient. La première version n'ouvrait
  l'en-tête qu'à partir de deux lignes. L'audit a relevé que le même
  terme changeait alors de forme selon le nombre de niveaux.
- **« La position la plus haute sur l'ensemble des modèles »** pour
  l'ordre des niveaux. Deux modèles qui ordonnent les mêmes niveaux
  différemment, (l, m, n) puis (n, m, l), donnaient « m, l, n ».

## Taille

| Partie | Estimation du plan | Mesuré |
|---|---|---|
| Première version | | `R/` +606/−51, tests +426/−32 |
| Corrections de l'audit | | `R/` +154/−47, tests +404/−21 |
| Total | 120 à 200 lignes | `R/` +760/−98 |

L'estimation comptait la composition du libellé. Elle ne comptait ni la
lecture de `terms()` pour chaque classe (multinom, lmer, coxph avec
`strata()`, polr, zeroinfl, betareg, svyglm), ni le bloc d'en-tête et
son test, ni les identifiants de `as.data.frame()`, ni la fusion des
ordres de niveaux.

## Vérification

Première version. Par l'agent : ses fichiers sous `CI=true`, les
balayages et les fichiers de rendu hors CI. Par moi : passe sur l'arbre
fusionné de 31 fichiers sous CI (18 445 attentes) et des trois fichiers
de rendu hors CI (523), sans échec ni erreur, aucun cliché nouveau.

Audit indépendant (un agent qui n'avait pas écrit le code, arbre
`576731c8` contre `8aec047b`) : cinq points. L'en-tête selon le nombre
de lignes (décision 3), l'aide de `order`, l'ordre des niveaux entre
modèles (décision 6), l'aide de `as.data.frame()`, le séparateur.

Corrections. Par l'agent : 21 fichiers sous CI, les quatre balayages
sous CI puis hors CI, les trois fichiers de rendu hors CI, puis 13
fichiers après la reprise sur `db13df1f` et trois après les dernières
retouches, sans échec, aucun cliché changé. Étalons du test porté par
l'en-tête : `car::Anova()` de types II et III et `drop1(test =
"Chisq")`. Par moi : diff de `R/` relu. Deux défauts sont sortis de
cette relecture.

- La page d'aide affichait `×` en toutes lettres à deux endroits
  (roxygen de `exponentiate`), abîmés par un script d'échappement de
  l'agent. Constaté dans `man/table_regression.Rd`, réparé. Un contrôle
  s'ajoute à chaque intégration : aucune suite `\\uXXXX` nouvelle dans
  `man/`.
- `.reg_interaction_block_terms()` rendait `"hp:wt"` pour une liste
  nommée de deux modèles et rien pour la même liste sans noms
  (exécuté : `main_checks/probe_l14_named_models.R`). Aucun tableau faux
  trouvé, le helper est corrigé et testé dans les deux cas.

Après l'entrée du lot, deux attentes de `test-rms_fixes.R` sont restées
rouges sur le main local. Elles cherchaient la ligne d'une interaction
avec un facteur parmi les lignes de coefficient, où elle n'est plus, et
un test de `drop` ne regardait plus aucune ligne d'interaction. Les
tableaux sont justes (exécuté : `main_checks/probe_rms_inter.R`, classes
rms, glm et coxph). Ce fichier n'était dans aucune des listes de passes
du lot. Test corrigé (`30ffa564`). Depuis, un lot passe la suite
complète sur son arbre avant d'entrer.

Un second reste est sorti à la suite complète du 11.12 :
`test-regression_frame_rms.R` cherchait le libellé donné par `labels` à
une ligne d'interaction dans `output = "data.frame"`. La ligne est une
ligne de niveau sous l'en-tête de son terme. Son libellé est un texte
d'affichage, que la console montre et que le tableau de données ne porte
pas, comme pour les niveaux d'un effet principal dans la 0.14.1
(exécuté sur le main et sur le code publié :
`main_checks/probe_rms_label.R`). Le test lit maintenant le tableau
imprimé (`334d02dc`).

Non vérifié : aucun rendu regardé à l'image. La vignette des modèles
mixtes montrera un en-tête « cses × Sector: » au-dessus de sa ligne.
Sa prose reste juste, d'après la lecture de l'agent.

Commits : `fa857f85`, `c4015ea2`, `576731c8` (main local le 10.12 au
soir), puis `4155567e`, `4aa6274c`, `824fa6ba`, `30f9fb6f`, `30ffa564`,
`334d02dc`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
