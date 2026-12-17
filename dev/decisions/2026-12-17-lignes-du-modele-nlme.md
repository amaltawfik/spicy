# ADR 2026-12-17 — Lignes du modèle nlme et refit standardisé d'un `lme`

**Statut** : fait sous délégation le 17 décembre 2026, à relire par Amal.
Un lot, deux défauts, tous deux dans la 0.14.1 publiée. Le second lit les
lignes que rend le premier.

## Contexte

`nlme::getData()` (nlme 3.1-173) retire les positions de `na.action` du
tableau entier, puis applique `subset`. Ces positions valent dans le cadre
déjà restreint par `subset`. Avec `subset` et une ligne retirée, il rend
des lignes que le modèle n'a pas utilisées. Avec `na.exclude`, il ne
retire rien. `.nlme_get_data()` s'appuyait dessus, et tous les lecteurs
des données d'un `lme` ou d'un `gls` passent par elle.

Le refit standardisé d'un `lme` mettait en score z toutes les colonnes
numériques du tableau et rejouait `weights`, `correlation` et `subset`
tels qu'écrits. Une fonction de variance ou une corrélation qui lit une
covariable numérique donnait un autre modèle, sans avertissement.

## Décisions

### 1. Les lignes du modèle (D1, D2)

Les lignes se lisent dans l'ajustement et ne sont jamais recalculées. Un
`lme` range les noms des lignes qu'il a utilisées dans
`rownames(fit$fitted)`, un `gls` dans `names(fit$fitted)`, dans l'ordre des
données, avec `subset` (aussi `~ expr`), `na.omit`, `na.exclude`,
`keep.data = FALSE`, tibble, data.table et `groupedData` (vérifié par
exécution, nlme 3.1-173). `.nlme_get_data()` cherche ces noms dans un
tableau candidat et en rend les lignes, dans cet ordre. Quand le modèle
a pris toutes les lignes du tableau, dans leur ordre, le tableau est rendu
tel quel, avec ses attributs.

Candidats, dans l'ordre : la copie gardée par `lme` (`fit$data`), puis
`data` évalué dans l'environnement de la formule, puis depuis l'espace de
noms de nlme (le chemin de `getData()`). Le premier qui passe est rendu,
sinon `NULL`. L'ordre compte : la première version évaluait d'abord
depuis l'espace de noms et lisait un objet global du même nom et du même
nombre de lignes à la place des données locales d'un ajustement fait dans
une fonction (β faux sans avertissement pour `lme(keep.data = FALSE)`,
trouvé à la relecture).

Contrôles d'un candidat évalué (la copie gardée n'en a pas besoin) :

- tous les noms de lignes s'y trouvent ;
- la réponse de la formule, évaluée sur ces lignes, égale celle que
  l'ajustement garde (valeurs ajustées plus résidus), à 1e-8 ;
- la partie fixe prédite sur ces lignes (`predict(level = 0)` pour un
  `lme`) égale les valeurs ajustées de niveau 0, à 1e-6. Une prédiction
  qui échoue garde le candidat quand chaque variable de la formule est
  encore une de ses colonnes : les noms et la réponse ont déjà passé. Si
  une variable manque, les données ont changé et le candidat est refusé.

Limite qui reste : une variable lue seulement par la fonction de variance
ou par la corrélation n'est pas contrôlée.

Un candidat refusé partout donne `NULL`, que les appelants traitent comme
« données introuvables ». Le message de `table_regression()` dit
maintenant « that object has changed or no longer exists ».

Options pesées : corriger chaque appelant (onze sites) ; réévaluer
`subset` et retirer les positions de `na.action` (première version de ce
lot, qui recalculait les lignes et dépendait de l'endroit où `subset`
s'évalue). Rejetées : les noms rangés dans l'ajustement donnent les lignes
sans rien recalculer.

L'AME d'un `lme` ou d'un `gls` reçoit ces lignes par
`marginaleffects::set_modeldata()`, comme plm. Sinon insight lisait
l'objet global du même nom (l'AME était alors refusée par la garde des
données) et n'appliquait pas un `subset` écrit `~ expr`.

Au passage, `cluster_lookup_data()` (`R/abort.R`) lisait `model.frame()`
d'un `lme`, qui est sa structure et non des données : `vcov = "CR2"` avec
`cluster = "Subject"` échouait dès qu'une ligne était retirée (« valeur
manquante là où TRUE / FALSE est requis » sur la base, « `cluster` has
length 108 but the model requires length 103 » sur la 0.14.1). Elle lit
maintenant `.nlme_get_data()`. Avec `subset` et des `NA`,
`clubSandwich::vcovCR()` échoue à son tour ; spicy le dit par son refus
habituel.

### 2. Le refit standardisé d'un `lme` (D5 à D10)

Le refit est le même modèle en unités standardisées.

- Lignes : celles de `.nlme_get_data()`. `subset` est retiré de l'appel.
- Colonnes en score z : les variables numériques de la formule fixe et
  des formules des effets aléatoires (`.lme_mean_vars()`). Les pentes
  aléatoires restent en score z, comme pour `lmer` et `glmmTMB`.
- Les arguments de l'appel, sauf `fixed`, `data` et `subset`, sont
  évalués une fois dans l'environnement de la formule (repli : comme
  avant) et passés par valeur. La consigne visait `weights` et
  `correlation`. Le test a montré le même défaut pour
  `na.action = act` avec `act` local à une fonction : l'élargissement
  coûte une ligne.
- Une covariable de `weights` ou de `correlation` qui est aussi en score z
  reçoit une copie brute (`.unused_column_name()`), et la formule de la
  structure pointe sur elle. Toutes les classes `varFunc` et `corStruct`
  de nlme rangent leur formule dans l'attribut `formula`, objet non
  initialisé compris (vérifié pour varPower, varFixed, varIdent, varExp,
  varConstPower, varConstProp, corAR1, corARMA, corCAR1, corCompSymm,
  corSymm, corExp). `varComb` est une liste : chaque composante est
  réécrite. Une formule à un côté passée à `weights` aussi. Une classe
  dont l'attribut manque est refusée.
- Une fonction de variance des valeurs ajustées (`fitted(.)`, `resid(.)`,
  donc `varPower()`, `varExp()`, `varConstPower()` et `varConstProp()`
  sans `form`) est refusée : elle n'a pas d'équivalent sur une réponse
  centrée réduite.
- L'avertissement dit la cause. `.compute_beta_rows_for_mixed()` garde
  son `NULL` et signale la raison par une condition
  `spicy_refit_declined`, que `.attach_beta_to_frame_coefs()` capte.
  Causes : données introuvables, appels de fonction dans la formule (avec
  la ligne de l'offset), fonction de variance des valeurs ajustées,
  argument de l'appel non évaluable, structure illisible, sinon le
  message du moteur. Vaut pour les quatre moteurs. Les phrases voisines
  n'ont pas de clé i18n : les nouvelles non plus.

Options pesées : copier la structure ajustée (`fit$modelStruct`) au lieu
de réévaluer l'appel. Rejetée : elle porte les paramètres estimés et les
covariables déjà calculées sur l'échelle brute, que nlme réutiliserait.
Taille : environ 200 lignes dans `R/standardize_lm.R`, commentaires
compris.

### 3. Aide (D12)

Une phrase dans `?table_regression_mixed`, à `standardized` : ce qui est
centré réduit, ce qui garde ses valeurs brutes, et le refus de
`varPower()` sans `form`.

## Étalons

- Lignes (D4) : le même modèle ajusté sur `d[lignes, ]` sans `subset` ni
  `NA`. Tout nombre de `as_regression_frame()` (B, AME, khi-deux
  partiels, β, statistiques d'ajustement, N, groupes), le test LR des
  effets aléatoires et les erreurs types CR2 sont égaux entre les deux
  ajustements à 1e-6. Variantes : `subset` numérique, sur un facteur,
  `na.exclude`, `NA` dans un prédicteur et dans la variable de groupe,
  `gls`, tibble, objet global de même nom, données triées, ligne inutile
  retirée, colonne de `subset` retirée, réponse ou prédicteur modifiés
  (ces deux derniers : `NULL`). Valeurs fixées hors de spicy : erreur type
  de `age` lue dans `summary(ref)$tTable` (0,1192241775), β de `age` refait
  à la main sur colonnes centrées réduites (0,5279223424), β de `age` du
  modèle additif sur les données locales, `B * sd(x) / sd(y)` (0,360603).
  Fichier `tests/testthat/test-nlme_model_rows.R`.
- Refit (D11) : `B * sd(x) / sd(y)` du modèle d'origine, écarts types sur
  les lignes du modèle (indicatrices : `B / sd(y)`). Exact sans
  interaction par équivariance de ML et REML sous une transformation
  affine de y et des colonnes de X, à structure de covariance identique
  sur l'échelle brute. Pour l'interaction (cas 14) et la pente aléatoire
  sous `pdDiag` : le refit à la main. Fichier
  `tests/testthat/test-lme_refit_structures.R`. Deux valeurs de la sonde
  fixées : cas 4, 0,51050 ; BW4, 0,09060 (0,0834 avant).

Sources : lecture du code de `nlme:::getData.lme` et `getData.gls`
(3.1-173), exécution des sondes du 17.12 (`$S/getdata_probe/`,
`$S/lme_refit/`, `$S/rows1217/`). Aucun manuel cité.
