# ADR 2026-12-18 — Quatre formulations françaises (décision 15)

**Statut** : approuvé par Amal le 18.12 vers 17 h 25 (point 15 de
`dev/_source/2026-12-18/decisions_amal_1218.md`), codé le même soir
dans le lot `lot-fr-1218b`.

## Contexte

Le relevé des phrases françaises du 16.12
(`dev/_source/2026-12-16/rapports/phrases_fr_nouvelles.md`, section
« Reste à Amal ») avait laissé quatre formulations à trancher. Les trois
premières sont des chaînes de `R/i18n_fr.R` qui n'existent pas dans la
0.14.1 publiée. La quatrième touche le code qui compose deux en-têtes.
Les chaînes anglaises ne changent pas.

## Décisions

### 1. « inverse du ratio de Mills »

`label_error_lambda` : « ratio de Mills inverse » devient « inverse du
ratio de Mills ». `note_error_lambda_def` : « coefficient du ratio de
Mills inverse » devient « coefficient de l'inverse du ratio de Mills »
(l'article suit le nom).

Source, lue le 18.12 par un agent dans l'exemplaire d'Amal : Wooldridge,
*Introduction à l'économétrie : une approche moderne*, 2e éd., De Boeck
Supérieur, 2018 (`wooldridge2018introduction` dans `master.bib`).
« inverse du ratio de Mills » y figure huit fois (p. 695, 714, 715, 717
et 724) et dans les mots-clés du chapitre 17 (liste de la p. 718,
« Inverse du ratio de Mills p. 695 »). Exemple, p. 714 : « E(v|z,s) est
simplement l'inverse du ratio de Mills, λ(zγ), quand s = 1 ». La forme
« ratio de Mills inversé » apparaît quatre fois (p. 695, 715 et 717) et
le glossaire (p. 971) écrit « Inverse du rapport de Mills ». La forme
qu'avait spicy n'y figure pas.

Réserve sur les pages : ce sont les folios imprimés, égaux à l'indice du
PDF moins 2. Le folio a été lu sur l'image aux p. 715, 718 et 971 et
déduit par ce décalage ailleurs.

Les autres chaînes françaises des modèles de sélection ont été comparées
aux termes de la section 17.5 du même manuel (« équation de sélection »,
« biais de sélection », « la procédure en deux étapes », « modèle de
régression censurée ») : aucune ne s'en écarte. Le titre « Modèle de
sélection de Heckman » reste tel quel.

### 2. Degrés de liberté de `lme`

`note_dist_t_containment` : « loi t, degrés de liberté « containment » »
devient « loi t aux degrés de liberté par inclusion (méthode
containment) ». La phrase prend la construction de ses voisines (« loi t
aux degrés de liberté de Satterthwaite ») et le terme anglais reste en
parenthèse, comme nom de la méthode, pour qui cherche dans la
documentation de nlme ou d'emmeans. Rendu complet :
« Valeurs p et IC : loi t aux degrés de liberté par inclusion (méthode
containment). »

### 3. `abbrev_p_of_test`

« valeur p du test, %s » devient d'abord « valeur p (%s) ». La
définition se lit alors pour chaque statistique qui remplit le trou,
sans accord à faire. Mais le terme portait déjà « (type II) »
(`abbrev_partial_type`), d'où deux parenthèses emboîtées dans chaque
rendu.

Complément du 19.12, décidé par le coordinateur : en français, le type
passe entre crochets à l'intérieur de la parenthèse. La clé prend deux
trous, la statistique et le type, dans les deux catalogues :

- anglais : `"p-value of the %s (Type %s)"`, rendu identique au
  caractère près à celui d'avant (« p-value of the partial F statistic
  (Type II) ») ;
- français : `"valeur\u00A0p (%s [type %s])"`.

Dans `R/regression_titlefooter.R`, le constructeur des abréviations
appelle `per_model()` avec un composeur `p_typed()` pour la colonne
`partial_p` renommée, au lieu d'envelopper un terme déjà composé. Aucune
opération sur une chaîne composée. La statistique seule (« F =
statistique F partielle (type II) ») garde sa parenthèse dans les deux
langues.

Rendus rejoués (birthwt, colonne renommée « Pg ») :

- lm : « Pg = valeur p (statistique F partielle [type II]) » ;
- lm sous HC3 : « valeur p (statistique F partielle de Wald [type II]) » ;
- lm sous CR2 : « valeur p (statistique F partielle, test du T² de
  Hotelling approché avec degrés de liberté robustes aux grappes [type
  II]) » ;
- glm : « valeur p (khi-deux partiel du rapport de vraisemblance [type
  II]) » ; sous HC3 : « valeur p (khi-deux partiel de Wald [type II]) » ;
- deux modèles : « Pg (Modèle 2) = valeur p (khi-deux partiel de Wald
  [type II]) ».

Sources :

- APA 7, § 6.8 et 6.9 (pas de parenthèses imbriquées, crochets à
  l'intérieur), relus à la page le 2026-12-04 (fiche
  `reference_norms_verified_2026-12-04`), pas relus pour ce lot.
- Imprimerie nationale, *Lexique des règles typographiques en usage à
  l'Imprimerie nationale*, 2002, article « Ponctuation », folio 147
  (indice PDF 148, folio lu dans la couche de texte, en pied de page, et
  non sur l'image) : « Les crochets servent à encadrer une intercalation
  à l'intérieur d'une parenthèse ou immédiatement après une parenthèse. »

### 4. Marque décimale de l'en-tête affiché des colonnes RMST et différence de risque

L'en-tête qu'un lecteur voit écrit l'horizon avec la marque décimale du
tableau (`decimal_mark`), comme la note le fait déjà (« [0 ; 365,25] »)
et comme l'en-tête de l'intervalle depuis la décision 27
(`.ci_pct_display()`). La clé de colonne garde le point et reste la clé
anglaise.

- « La marque de la langue » se lit comme la marque du tableau : spicy
  ne déduit aucune marque de la langue (`decimal_mark = "."` par défaut,
  en français aussi), et suivre la langue aurait écrit « 365,25 » dans
  l'en-tête au-dessus d'une note qui écrit « 365.25 ». Conséquence : un
  tableau anglais en `decimal_mark = ","` affiche aussi
  « dRMST (365,25) », comme il affiche déjà « 97,5% CI ».
- La séparation existait : `build_column_spec()` fait deux passes, celle
  des en-têtes avec la marque du tableau et celle des noms avec le point
  et le registre anglais. Seule la passe des en-têtes formatait l'horizon
  sans marque. Le correctif passe `decimal_mark` à
  `.estimand_horizon_str()` dans les deux entrées `rmst` et `risk_diff`
  de `.column_spec_pass()` (`R/regression_render.R`), et met à jour les
  commentaires de ce fichier et de `R/regression_survival_estimands.R`.
  Deux appels changés, aucun assistant nouveau.
- Avant, dans la 0.14.1 comme sur `763ce4c8` : `decimal_mark = ","`
  affichait « dRMST (365.25) » dans la console et dans chaque moteur.
- Après (rejoué sur `coxph(Surv(time, status) ~ age + sex)` de
  `survival::lung`, `tau = 365.25`, `at_time = 182.5`) : « dRMST
  (365,25) » et « dRisk (182,5) » dans la console, gt, tinytable (et le
  Typst qu'il écrit), flextable, Word et Excel. Les noms de
  `as.data.frame()`, de `output = "data.frame"`, du `body` structuré et
  de `col_meta` restent « dRMST (365.25) », identiques à l'appel anglais.
  `tidy()`, `output = "long"` et `inline()` ne portent pas l'en-tête.
  En `decimal_mark = "."`, rien ne change, en anglais comme en français.

Étalon : le test « the shown horizon takes the decimal mark, the column
key the point » (`test-survival_estimands.R`) fixe l'en-tête affiché
dans chaque moteur et l'égalité des noms machine avec ceux de l'appel
anglais.
