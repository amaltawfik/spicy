# ADR 2026-12-10 — Six arguments courts de `table_regression()`

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est le point
16 de `dev/_source/2026-12-09/plan_0.15.md`. L'écriture directe d'un
fichier (16g) est dans `2026-12-10-excel-append-et-file.md`. Les
décisions 7 à 13 viennent de l'audit indépendant du lot, les décisions
14 et 15 de la relecture des corrections.

## Contexte

Six réglages manquaient pour composer un tableau sans le retoucher à la
main : l'ordre des lignes, le texte des en-têtes, un `exponentiate` par
modèle, la valeur p ajustée à côté de la brute, les statistiques
d'ajustement dans la note et des lignes libres au bas du tableau.

## Décisions

### Les six arguments

1. **`order`** prend des motifs, appariés comme ceux de `keep`. Les
   termes retenus viennent d'abord, dans l'ordre des motifs, puis les
   autres dans l'ordre du modèle. Un facteur ou un terme à plusieurs
   colonnes se déplace entier, en-tête compris. L'ordre se règle dans
   chaque bloc de coefficients et les blocs gardent leur place. La
   constante, les seuils et les effets aléatoires sont exemptés, comme
   de `keep` : un motif qui ne retient que la constante est une erreur
   qui nomme `intercept_position`. `order` passe après `keep` et `drop`
   et ne change ni l'un ni l'autre.
2. **`column_labels`** est nommé par jeton de `show_columns` :
   `c(b = "OR", ci = "95% CI")`. Le texte remplace l'en-tête tel quel,
   dans tous les modèles et dans les noms de colonnes de
   `output = "data.frame"`. `output = "long"` et `tidy()` gardent leurs
   noms. Le libellé de `ci` coiffe l'intervalle, dont les bornes gardent
   « LL » et « UL ». Un jeton que le tableau ne montre pas est une
   erreur, deux colonnes d'un modèle sous le même en-tête aussi. La note
   ne définit plus une abréviation que seul un en-tête renommé portait.
3. **`exponentiate`** accepte une valeur par modèle. Chaque modèle sort
   comme dans son tableau seul.
4. **Jeton `"p_adj"`**. Avec lui, `p` reste la valeur brute et « p adj. »
   montre la valeur ajustée. Les étoiles suivent la valeur ajustée. Le
   jeton sans `p_adjust` est une erreur. `output = "long"` et `tidy()`
   gardent toujours la valeur brute dans `p_unadjusted`, après `p.value`,
   que le jeton soit affiché ou non. L'en-tête est « p adj. » et non
   « q », qui désigne le taux de fausses découvertes et serait faux pour
   Holm.
5. **`fit_stats_layout = "note"`**. Les statistiques d'ajustement
   quittent le corps du tableau et forment une phrase par modèle, en
   tête du deuxième paragraphe de la note : « N = 32, R² = 0.83, AIC =
   156.7. ». Le libellé du modèle la précède quand le tableau en compte
   plusieurs. Refusé sous `show_columns = "none"`, dont le corps est fait
   de ces statistiques. `glance()` les garde.
6. **`add_rows`** prend un data frame : le libellé de chaque ligne dans
   la première colonne, puis une colonne par modèle. Les lignes se
   placent au bas du tableau, au-dessus des statistiques d'ajustement, et
   chaque valeur là où se met une statistique de son modèle. Une ligne
   sans cellule remplie est un intertitre. Ces lignes décrivent le
   tableau et non les modèles : `output = "long"`, `tidy()` et `glance()`
   les laissent de côté. Elles ont le rôle `"added"` dans
   `output = "data.frame"` et dans `as_structured()`, dont le contrat
   passe à la version 5.

### Après l'audit

7. **`exponentiate` nommé** s'apparie par nom aux modèles. Les noms
   doivent être exactement ceux des modèles, sinon l'appel est refusé.
   Le lot l'appliquait par position sans rien dire : avec
   `c(b = TRUE, a = FALSE)`, c'est `a` qui sortait en rapports de cotes.
8. **La note ne cite jamais un en-tête que le tableau ne montre pas.**
   Une phrase qui nomme une colonne renommée par `column_labels` prend le
   libellé donné. La glose d'`exponentiate` dit la grandeur en toutes
   lettres quand la colonne ne s'appelle plus « OR ».
9. **Nombres de `add_rows`** : le format se décide par ligne, comme pour
   une statistique d'ajustement. Une ligne dont tous les nombres sont
   entiers s'imprime en effectifs, toute autre avec `digits` décimales.
   La règle du lot lisait le type de stockage : `32` tapé sans `L` sortait
   « 32.00 », et une colonne qui mêle 32 et 0,25 est forcément en double.
   Un nombre non fini est refusé. Excel reçoit des nombres avec leur
   format, pas du texte.
10. **Colonne « p adj. »**. Une ligne hors de la famille ajustée
    (constante, seuils) y a une cellule vide. Toute colonne de valeurs p
    ajustées prend cet en-tête dès que le tableau montre `p_adj` : celles
    des AME, du RMST et de la différence de risque sont ajustées dans
    leur famille et s'appelaient « p », à côté d'un « p » de B qui est
    brut.
11. **Un seul séparateur dans la phrase des statistiques** : le
    point-virgule dès qu'un item d'un modèle contient une virgule
    (virgule décimale, degrés de liberté d'un test de changement). Le lot
    le choisissait modèle par modèle.
12. **Texte dans une colonne de nombres**, au bas du tableau. Un texte ne
    compte plus dans l'alignement décimal de sa colonne. Il est centré
    sur le séparateur décimal quand il est plus court que les nombres, et
    il occupe la cellule quand il est plus long, les nombres centrés
    dessous. Le « Yes » des effets fixes, déjà publié, ne bouge pas. Les
    moteurs riches laissent ce texte sans remplissage.
13. Un modèle multinomial seul ne prend plus « Model 1: » devant sa
    phrase. L'avertissement d'un motif sans effet dit quand la ligne
    qu'il reconnaît est exemptée (seuil, effet aléatoire) et nomme
    l'argument qui la gouverne.

### Après la relecture des corrections

14. **Colonnes de l'erreur type, de l'intervalle et du p des AME
    renommées.** Les phrases de la note qui les citent prennent le
    libellé donné, comme en décision 8. Le français garde « erreur
    standard » en toutes lettres. « CI » reste définie quand un autre
    intervalle du tableau la porte encore.
15. **Une abréviation qu'une phrase de la note emploie reste définie**,
    qu'un en-tête la porte ou non. Sous `column_labels = c(ame = "…")`,
    les phrases sur les AME disent encore « AME » et la note la définit.
    Le symbole se cherche comme mot, pluriel compris, dans toutes les
    phrases de la note, le texte donné par `note` aussi. L'exemption du
    style s'applique ensuite, comme avant. Le même trou existait pour
    « CI » (« profile likelihood CIs » d'un modèle mixte), pour « HR »
    d'un `clm` cloglog et pour « SE » sous
    `spicy_style(abbreviations = "all")`.

## Écarté

- « q » comme en-tête de la valeur ajustée.
- Un `exponentiate` nommé qui ne couvre qu'une partie des modèles : la
  valeur des autres resterait implicite.
- Le format des nombres de `add_rows` par type de stockage.
- Le texte aligné à droite dans sa cellule, ma première décision. La
  règle publiée centre déjà le « Yes » des effets fixes sur le séparateur
  décimal, comme `etable()` de fixest et les colonnes S de siunitx.
  L'aligner à droite aurait déplacé un rendu publié.
- Un jeton `ame_p_adj` pour montrer aussi la valeur brute des AME : à
  voir si quelqu'un le demande.
- Refuser un libellé de `add_rows` qui double celui d'une statistique
  d'ajustement : c'est le choix de l'utilisateur.
- Réécrire les phrases sur les AME avec le libellé donné à la colonne.
  Il y en a une dizaine dans chaque langue et le libellé est libre.
  Garder l'abréviation définie suffit à la note.

## Chiffres

Exécuté par l'auditeur (scratchpad `audit_l16/`), sur une copie figée du
lot et une copie de sa base :

- Sans les six arguments, dix-huit tableaux sont identiques entre les
  deux arbres : console, data frame, sortie longue, `tidy()`, `glance()`,
  note et corps de `as_structured()`. Seul écart, documenté : la colonne
  `p_unadjusted` sous `p_adjust`.
- La colonne « p adj. » égale `p.adjust()` sur la famille que la note
  annonce (écart 0, à un et deux modèles), et `p_unadjusted` la valeur
  du tableau sans ajustement (écart 0).
- Sous `exponentiate` par modèle, chaque modèle égale son tableau seul
  (écart 0).
- Chaque nombre de la phrase des statistiques égale la cellule du
  tableau en lignes, arrondi compris.
- Une trentaine d'entrées fautives lèvent toutes une erreur classée qui
  dit quoi faire. Aucune erreur brute de R.

## Taille

| Point | Estimation du plan (`R/`) | Mesuré (`R/`) |
|---|---|---|
| `order` | 40 à 70 | +297/−20 |
| `column_labels` | 50 à 90 | +163/−9 |
| `exponentiate` | 30 à 50 | +116/−21 |
| `p_adj` | 80 à 130 | +254/−26 |
| `fit_stats_layout = "note"` | 80 à 150 | +180/−5 |
| `add_rows` | 150 à 250 | +296/−18 |
| Total des six commits | 430 à 740 | +1300/−97, tests +818/−5 |
| Corrections de l'audit et alignement (huit commits) | | +649/−120, tests +576/−32 |
| Abréviation gardée (décision 15) | | +48, tests +172/−7 |

Le lot mesure le double de l'estimation. Celle-ci comptait le cas d'un
`lm` en colonnes. Le code couvre les blocs de composantes, le
multinomial en lignes et en colonnes, `layout = "stacked"`, la vue typée
et les sept moteurs.

## Vérification

Par l'agent, avant l'audit : 30 fichiers de tests, 18 921 attentes, sans
échec.

Par l'auditeur : les points ci-dessus, trois défauts d'affichage, deux
messages inexacts et cinq détails, tous repris dans les décisions 7 à 13.

Par l'agent, après les corrections : suite complète sous `CI=true`,
8 435 blocs, 59 219 attentes, 4 échecs, tous hors du lot. Deux venaient
des clés i18n nouvelles, corrigées ensuite. Les deux autres étaient
déjà corrigés sur le main. Après le huitième commit : 9 fichiers
(3 755 attentes) et les trois fichiers de rendu hors CI (523 attentes),
sans échec.

Sondes exécutées par l'agent, demandées par l'audit : `add_rows` sous
`fit_stats_layout = "merged"` (cellule fusionnée dans Typst, flextable
et HTML), un modèle de sélection à côté d'un `lm`, les effets fixes de
fixest, `rms::ols`, un `stan_glm` en cache. L'invariant des
abréviations tient dans six configurations, dont `ci` renommé pendant
que l'intervalle des AME reste affiché.

Par moi : lecture du correctif d'alignement. Reprise des commits sur le
main, avec un conflit dans `R/table_regression.R` : le main relaie
depuis les avertissements donnés une fois par tableau, le lot passait
l'`exponentiate` par modèle, la résolution garde les deux. Exécuté : en
LaTeX, la ligne ajoutée est fusionnée comme les statistiques
d'ajustement (`cell{1,7-10}{2}={c=3}`, syntaxe tabularray). L'agent
avait cherché `\multicolumn` et conclu à tort qu'elle ne l'était pas.
Passe sur l'arbre fusionné après les treize premiers commits, un
processus R par fichier, `CI=true` : 39 fichiers, 20 227 attentes, aucun
échec, aucun cliché modifié. Elle a montré une erreur dans un test du
lot : `nobs()` appelé sur un `multinom`, classe sans méthode dans nnet. L'appel ne passait que quand broom, qui en enregistre une,
était déjà chargé par un fichier de tests précédent. Test corrigé
(`8f5ac67c`), le code du package n'était pas en cause. Seconde passe
après les trois derniers commits : 6 fichiers (notes, clés i18n,
`table_regression`), 3 035 attentes, sans échec ni cliché modifié.
`document()` ne change rien, formatage et sentinelle ASCII propres.

Non vérifié : le rendu visuel de Word, de gt et de flextable (seul le
contenu a été extrait), les modèles bayésiens autres que le `stan_glm`
en cache.

Commits sur le main : `028012f5` à `30aa5630` (treize), `422efee7`
(décision 14), `98f26cc2` (décision 15), `8f5ac67c` (test).

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
