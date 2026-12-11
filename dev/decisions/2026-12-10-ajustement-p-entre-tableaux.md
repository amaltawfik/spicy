# ADR 2026-12-10 — `p_adjust_tables()` : une famille de tests sur plusieurs tableaux

**Statut** : décidé sous délégation les 10 et 11 décembre 2026, dans le
périmètre fixé par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »).
C'est le point 19 de `dev/_source/2026-12-09/plan_0.15.md`.

## Contexte

Chaque fonction de tableau ajuste ses propres valeurs p par `p_adjust`.
Un rapport qui pose la même question dans plusieurs tableaux a une
famille de tests qui les traverse. Jusqu'ici, l'ajuster demandait de
relever les p à la main et de les recopier.

## Décisions

1. **La fonction prend les appels, pas les tableaux.**
   `p_adjust_tables(a = table_continuous(...), b = table_regression(...),
   method = "holm")` capture les appels, les évalue une première fois
   pour relever les p bruts, ajuste les familles par `stats::p.adjust()`,
   puis réévalue chaque appel avec ses valeurs ajustées, par le même code
   que son propre `p_adjust`. Le tableau, sa note et toutes ses sorties
   sont donc ceux que la fonction construit. Prendre des tableaux déjà
   construits aurait demandé de récrire dans chaque objet les p, les
   étoiles et la note de chaque sortie. Le prix : un tableau prend deux
   fois son temps. L'aide le dit et conseille d'ajuster les modèles
   avant l'appel.
2. **La famille se compte type par type, comme dans un tableau seul.**
   Les tests des tableaux descriptifs et les coefficients des
   régressions forment la famille principale. Les p des AME forment une
   famille à part, ceux du dRMST et du dRisk aussi. Un p que le tableau
   ne montre pas reste hors de la famille et s'ajuste dans son tableau.
3. **Un seul prédicat dit ce qu'un tableau de régression montre**,
   `.reg_p_families_shown()` : les coefficients sous `p`, `p_adj` ou des
   étoiles sur `b` ou `beta`, les AME sous `ame_p` ou des étoiles sur
   `ame`, le dRMST sous `rmst_p`, le dRisk sous `risk_diff_p`. Il règle
   la phrase d'ajustement du tableau seul, l'entrée dans la famille et
   le refus d'un tableau sans p. Conséquence hors d'une famille : un
   tableau qui ne montre ni colonne de p ni étoile n'écrit plus de
   phrase d'ajustement.
4. **Seul le tableau écrit dans l'appel entre dans la famille.** Un
   tableau que le code de l'utilisateur construit pendant l'évaluation,
   dans un argument ou dans une fonction à lui, garde son ajustement et
   sa note. Le critère est l'auteur de l'appel et non la profondeur :
   chaque fonction de tableau commence par
   `.p_family_enter(parent.frame())`, qui compte un niveau quand
   l'appelant n'est pas du code de spicy. `table_regression()` appelé
   par `table_regression_uv()`, par `table_regression_outcomes()` ou par
   `layout = "stacked"` reste au niveau 1. Un test de garde vérifie que
   les 13 fonctions commencent par cet appel et que leurs `on.exit()`
   portent `add = TRUE`.
5. **Rien ne s'écrit ni ne se tire deux fois.** Un fichier s'écrit à la
   seconde évaluation, un avertissement est donné une fois, et l'état du
   générateur aléatoire est rétabli entre les deux évaluations. Si les p
   bruts d'un tableau diffèrent d'une évaluation à l'autre, l'appel est
   refusé.
6. **Le pipe natif seul.** R réécrit `|>` à la lecture, l'appel reste
   visible. `%>%` cache l'appel : il est refusé, avec un message qui dit
   d'écrire `|>` ou de passer les données en argument.
7. **Un coefficient et son coefficient standardisé sont deux écritures
   du même test**, qui n'entre qu'une fois dans la famille. L'écriture
   qui entre est celle que le tableau montre : les lignes B, ou les
   lignes beta quand le tableau ne montre que des étoiles sur `beta`.
   L'autre est ajustée à sa place : ses p bruts remplacent ceux de la
   première dans la famille, et `p.adjust()` est relu aux mêmes
   positions. Des p bruts égaux donnent donc le même p ajusté. Des p
   bruts différents (`standardized = "refit"` avec une interaction) sont
   chacun ajustés pour la même multiplicité.
8. **Sorties machine.** Sous `p_adjust`, une sortie qui porte un p ajusté
   porte `p_unadjusted` à côté : `tidy()`, `glance()`, `output = "long"`.
   Sans ajustement, la colonne est absente. `as.data.frame()` reste le
   tableau tel qu'il s'affiche, sans colonne brute.
9. **`table_continuous_lm()` gagne `p_adjust`**, qui lui manquait pour
   entrer dans une famille.

## Écarté

- **Réécrire `%>%` à la main** (le point, les accolades, `f` sans
  parenthèses) : une copie fragile de magrittr.
- **La profondeur d'appel comme critère d'entrée.**
  `table_regression_uv()` appelle `table_regression()`, et ce tableau
  interne fait partie du sien.
- **Copier sur la ligne beta le p ajusté de la ligne B.** Faux dès que
  les deux tests diffèrent.
- **Une colonne `p_unadjusted` dans `as.data.frame()`** : elle changerait
  le tableau affiché.
- **Une seule phrase quand une pile montre la famille dans deux
  colonnes**, `p` et `p_adj`. Les deux phrases sont justes et chacune
  nomme sa colonne.

## Laissé à Amal

`tidy()` de `table_multiresponse()` porte une colonne `p_unadjusted`
vide quand rien n'est ajusté, dans la 0.14.1 déjà (exécuté sur le code
publié). La règle de la décision 8 la retirerait. C'est un changement
d'une sortie publiée : non fait.

Tranché par Amal le 2026-12-11 : la règle la plus robuste, même si
c'est une rupture. La colonne est retirée sans ajustement (`3c392e1e`,
`R/` +13/−6, entrée dans les ruptures de NEWS). L'inventaire par
exécution des treize fonctions à `p_adjust` n'a trouvé que ce cas, sous
`p_adjust = "none"` et sans `by`. `as.data.frame()` ne porte la colonne
dans aucun tableau.

## Taille

| Partie | Estimation du plan | Mesuré |
| --- | --- | --- |
| Première version, corrections du premier audit, retouches | | `R/` +1 242/−119, tests +1 739/−4 |
| Corrections du second audit | | `R/` +114/−18, tests +199/−3 |
| Total | 220 à 320 lignes | `R/` +1 344/−125, tests +1 938/−7 |

L'estimation comptait la fonction et ses deux évaluations. Elle ne
comptait pas la garde d'entrée dans 13 fonctions, le prédicat commun à
la note, à la famille et au refus, les phrases des piles descriptives,
`p_adjust` de `table_continuous_lm()`, ni `p_unadjusted` dans `glance()`
de neuf fonctions.

## Vérification

Premier audit indépendant (un agent qui n'avait pas écrit le code, arbre
`eea210dc` contre `02d499e3`). Nombres justes : écart nul avec
`p.adjust()` des p bruts de chaque tableau construit seul, pour les sept
méthodes et des familles de deux à dix tableaux (descriptifs,
régression, uv, outcomes, ordinal, multinomial, mixte, enquête, AME,
survie). Hors d'une famille, 68 cas identiques à la référence, quatre
écarts voulus mis à part. Huit points, sept traités : le tableau interne
qui entrait dans la famille (décision 4), `%>%` (décision 6), `method`
sans nom, `p_unadjusted` de `table_continuous_lm()`, le prédicat
(décision 3), la durée de l'exemple, la ponctuation de l'aide. Le
huitième est le dernier point d'« Écarté ».

Second audit (arbre `a96e806e` contre `8a55fbac`). Conformes par
exécution : 41 appels hors famille, les nombres pour holm, BH et
bonferroni, les niveaux, les neuf refus, les notes en anglais et en
français, `p_unadjusted` sous ajustement dans les 13 fonctions. Un
défaut : les étoiles sur β se lisaient sur un p ajusté dans le tableau
seul, `-0.63***` là où la famille donne `**` (décision 7). Quatre points
mineurs : l'aide proposait `table_stack(!!!res)`, qui échoue sur son
exemple, `p_unadjusted` vide sans ajustement dans `table_battery()` et
son jumeau, le message d'un appel enveloppé, un test du dRisk seul.

Par l'agent, après chaque tour : sa liste de fichiers sous CI,
`refusal_messages` et les trois fichiers de rendu hors CI, sans échec.
Par moi : diffs des corrections relus. Suite entière sous CI sur l'arbre
repris par-dessus `f3ee4256` (`7931bad5`, 351 fichiers répartis sur
quatre processus R, 61 298 attentes) : aucun échec, aucune erreur, aucun
cliché nouveau. Un avertissement de plus que sur la base, dans
`test-correctness-sweep.R` : il sort aussi sur la base quand le fichier
tourne seul, c'est un message donné une fois par processus. Les trois
changements de note que NEWS annonce sont vérifiés contre le code publié
(`main_checks/probe_news_l19.R`).

Non vérifié : les sorties Word, HTML et Typst d'un tableau en famille
(Excel seul), la durée de l'exemple avec le paquet installé.

Commits : seize, de `24c0af9a` à `7931bad5`, puis `b49b7071` pour NEWS.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.

Seconde barrière du même jour sur `946acba7`, qui porte le retrait de
`p_unadjusted` et le correctif de `.w` : suite de 352 fichiers sans
échec ni erreur (61 454 attentes), check fidèle à 0 erreur, 0
avertissement et 0 NOTE, le reste sans échec.
