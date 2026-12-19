# ADR 2026-12-18 — Les modèles de panel pondérés de plm

**Statut** : décision 4 du 18 décembre 2026, approuvée par Amal (ouvrir
la partie qui a un étalon), mesurée et codée le même soir (lot `plm`),
à relire par Amal.

## Contexte

Le lot du 17.12 (`dev/decisions/2026-12-17-plm.md`) refusait tout
`plm(weights = )`. La sonde du 18.12
(`dev/_source/2026-12-18/sondes/plm_poids/`, dépôt principal) a montré
qu'une partie de ces ajustements égale un modèle pondéré connu. Le lot
l'a étendue (`probe2.R` et sa sortie, scratchpad du lot) : trois jeux
réels (`Grunfeld` 10 × 20 cylindré, `Produc` 48 × 17 cylindré,
`EmplUK` 140 entreprises non cylindré), les trois effets, quatre schémas
de poids, `between`, `fd`, instruments, poids nuls, poids `NA`,
`subset`, lignes mélangées. plm 2.6-7, fixest 0.14.2, R 4.6.2.

Ce que fait plm (source de `plm:::plm.fit`, lue) : il transforme `y` et
`X` sans les poids (centrage, quasi-centrage, différences, moyennes),
multiplie les lignes transformées par `sqrt(w)`, puis appelle `lm()`.
`residuals(fit)` vaut donc `sqrt(w) e` (mesuré, écart 1e-16) et
`model.matrix(fit)` le plan transformé non pondéré. `fit$weights` suit
les lignes de `model.frame(fit)` (vérifié sur des lignes mélangées).

## Décisions

### 1. Ce qui est ouvert

| Ajustement | Étalon | Écart mesuré |
|---|---|---|
| `pooling`, poids quelconques | `lm(weights = )` | coefficients et erreurs types 0, ddl et n égaux (Grunfeld, Produc, EmplUK, `subset`, poids `NA`) |
| `within` individuel, poids constants dans chaque individu | LSDV pondéré, `feols(weights = )` | ≤ 5e-14 (trois jeux, EmplUK non cylindré compris) |
| `within` temporel, poids constants dans chaque période | LSDV pondéré, `feols(weights = )` | ≤ 3e-14 (trois jeux) |
| `within` à deux effets, tous les poids égaux | le même ajustement sans poids | 1e-10 |

La condition « poids constants » porte sur les groupes de l'effet
absorbé : l'individu, la période, ou toutes les lignes pour deux effets.
Mesure : sous deux effets, des poids constants par individu donnent
8e-3 d'écart sur Grunfeld et 8e-2 sur Produc, des poids constants par
individu et par période (produit) 7e-3. Le centrage double non pondéré
n'est le centrage pondéré que si tous les poids sont égaux.

La détection est exacte (`z != z[1]`) et lue sur les lignes de
l'ajustement (`fit$weights` et l'index de `model.frame(fit)`). Des
poids tous égaux à 1 ne sont pas des poids (`.has_real_weights()`).

### 2. Ce qui reste refusé, avec la cause

Classe `spicy_unsupported`, dans `.plm_weights_refusal()`, appelée par
le refus de périmètre (`.plm_scope_refusal()`), donc avant tout calcul.

- **Lignes de poids nul** : plm les compte dans n et dans les ddl
  résiduels (mesuré : n 200 contre 195 pour `lm`, ddl 197 contre 192,
  erreurs types à 1,3 % ; `within` dont une entreprise pèse 0 : ddl 188
  contre 169, 5,2 %). Les coefficients sont justes, mais rendre le
  tableau du modèle sans ces lignes demanderait de refaire n, les ddl,
  les erreurs types, les tests et les groupes : refus par l'assistant
  commun `.refuse_zero_weights()`, remède « retirer les lignes et
  réajuster », essayé (198 observations, tableau rendu). Le refus vient
  avant celui des poids variables : une ligne nulle dans un individu
  fait varier ses poids, et la cause première est le poids nul.
- **`within` à poids variables dans un groupe de l'effet** : le message
  donne le nombre d'unités où les poids varient (« within 3 of the 10
  `firm` units ») et renvoie à `fixest::feols(y ~ x | firm, weights =
  ~w)`, essayé (tableau rendu, effets individuels et doubles). Écarts mesurés sans refus : entre 0,16 % et 1,5 % sur les
  coefficients.
- **`between` et `fd`** : plm multiplie les lignes transformées, moins
  nombreuses, par les poids des lignes des données. Mesuré : `fd`
  s'arrête toujours dans plm (« variable lengths differ ») ; `between`
  aussi, sauf avec une ligne par individu (une seule période), où il
  s'ajuste. Refus des deux par un même message ; remède pour `fd`, un
  `pooling` des différences (`plm(diff(y) ~ diff(x), model =
  "pooling", weights = w)`), essayé (tableau rendu).
- **`random`** : refus gardé (sonde du 18.12 : composantes de la
  variance calculées sans les poids, erreurs types à 39 % de celles du
  panel aux lignes répétées). Remède : sans poids, ou `pooling` ou
  `within` pondéré.
- **Instruments** : plm refuse lui-même (« argument 'weights' not yet
  implemented for instrumental variable models », mesuré pour `pooling`
  et `within`). Rien à faire.
### 2 bis. Variance par grappes sous poids (relecture du 19.12)

Le premier état refusait toute variance robuste d'un ajustement pondéré.
À la relecture, le coordinateur a demandé d'ouvrir ce qui a un étalon
exact. Sonde `probe_cr.R` (scratchpad du lot), clubSandwich 0.7.1,
sandwich 3.1-3, fixest 0.14.2 :

- La sandwich d'Arellano pondérée est celle de `.plm_arellano()` avec
  `sqrt(w) X` (les résidus de plm valent déjà `sqrt(w) e`). Pooling :
  égale à `sandwich::vcovCL()` et au CR0 et CR1 de clubSandwich sur le
  `lm(weights = )`, à 1e-15 (grappes `firm` et une grappe externe qui
  contient les entreprises). Within, poids non entiers et entiers :
  égale au `vcovCL()` du LSDV pondéré et à `feols(weights =, cluster =)`
  sans correction, à 1e-14. CR1S égal au défaut de fixest à 1e-14,
  `K` compté comme sans poids. EmplUK non cylindré : 1e-15.
- clubSandwich lit un plm sans ses poids : CR0 à 37 % de celui du `lm`
  pondéré en pooling, 27 à 31 % en within, et les ddl de Satterthwaite
  de `coef_test()` diffèrent (7,64 contre 6,63).
- Pooling : CR2 et CR3 de clubSandwich sur le `lm` pondéré ne dépendent
  pas de `inverse_var` (écart 0). Étalon sans ambiguïté.
- Within : sur le LSDV pondéré, CR2 diffère de celui du plm (11 à 37 %)
  et CR3 est singulier quand la grappe contient l'effet. Pas de réponse
  unique.

Décision :

- Pooling pondéré : CR0 à CR3 et CR1S ouverts. Les CR2 et CR3 et les
  ddl de Satterthwaite viennent de clubSandwich sur le `lm` des lignes
  de l'ajustement avec ses poids (`.plm_club_fit()`), la grappe passée
  sur ces lignes. CR1S teste sur t(G − 1).
- Within pondéré : CR1S seul (t(G − 1), sans clubSandwich). CR0 et CR1
  sont refusés, car leurs ddl de Satterthwaite viendraient de
  clubSandwich, et CR2 et CR3 aussi, sans réponse unique. Le message dit
  la cause et renvoie à `"CR1S"`. Cellule : « no CR0, CR1, CR2 or CR3
  for a weighted within fit », via `.REG_VCOV_FIT_REFUSED` (la clause
  des instruments vient avant pour que le message cite la bonne).
- `HC*`, bootstrap, jackknife : les refus existants. Leur remède ne nomme
  que les variances que l'ajustement prend, lues dans le registre
  (relecture du 19.12) : `CR1S` seul pour un within pondéré, sans CR2 ni
  CR3 pour un modèle à instruments, la cause pour un between ou un
  modèle à effets aléatoires individuels et temporels. Ce dernier est
  « classical only » dans le registre, comme le between.
- Ce que le cadre transmet à l'AME et au lot ddl : `info$vcov_matrix`
  est la matrice pondérée ; sous CR0 à CR3 d'un pooling pondéré,
  l'objet clubSandwich est calculé sur le `lm` équivalent (pas sur le
  plm), et `rob$df` porte ses ddl de Satterthwaite.

Taille : environ 45 lignes de R/ pour ce point.

### 3. Statistiques d'ajustement sous poids

plm calcule ses R² sans les poids (pooling 0,812204 contre 0,812946 ;
within 0,766 contre 0,659). spicy les calcule :

- `pooling` : `r2` et `adj_r2` de `summary(lm(weights = ))`,
  `1 - sum(w e²) / sum(w (y - ȳ_w)²)` (sans constante, `sum(w y²)` au
  dénominateur), ajustement `(n - 1) / ddl`. Égal à 1e-10.
- `within` : `r2` du LSDV pondéré, égal à `fixest::r2(, "r2")` et à
  `summary(lm)` ; `within_r2` = `1 - sum(w e²) / sum(w ỹ²)`, `ỹ` la
  réponse centrée par plm (sans les poids, juste puisque les poids sont
  constants dans chaque groupe), égal à `fixest::r2(, "wr2")` à 1e-10,
  individuel et temporel. Valeurs Grunfeld : 0,9302540111 et
  0,6593902600.
- `sigma` : la formule existante `sqrt(sum(u²) / ddl)` est déjà la
  pondérée (`u = sqrt(w) e`), égale à `summary(lm)$sigma` et
  `sigma(feols)`.
- `between_r2`, `overall_r2` (opt-in, R² de Stata) : sans étalon sous
  poids, vides. La cellule `fit_stats` du registre porte la condition
  « unweighted » ; demandés, ils sont refusés comme jeton sans valeur.
- n, `n_groups`, ddl : inchangés, égaux à l'étalon (aucune ligne de
  poids nul n'arrive jusque-là).
- Pas de F ni d'`adj_r2` pour `within`, comme sans poids. Pas de
  `weighted_nobs` (jeton absent de la classe ; ce serait une
  fonctionnalité).

### 4. Note, étiquette, AME, emboîtement

- La note dit « Weights: w. » (lue dans l'appel, sans code nouveau).
- `weights_kind` : `.weights_kind_from_fit()`, comme un `lm` (« case »
  si les poids varient). La variance classique se nomme « classical
  (WLS) » comme celle d'un `lm` pondéré ; des poids tous égaux la
  laissent « classical (OLS) ».
- AME : moyenne pondérée par `fit$weights` (chemin commun
  `.spicy_ame_fit_wts()`). Égale à `avg_slopes(lm LSDV, wts = w)` :
  0,09177935 pour `value` dans `inv ~ value * capital`, et à la moyenne
  pondérée des pentes calculée à la main ; la moyenne non pondérée
  diffère.
- `nested = TRUE` : refusé pour toute paire de plm (`nested_lrt =
  FALSE`), pondérée ou non. Vérifié par exécution.
- `table_regression_uv()` : la classe n'y entre pas.

## Fichiers

`R/regression_frame_plm.R` (refus, statistiques, étiquette, refus de
variance), `R/table_regression_models.R` (cellule `vcov`, prédicat,
condition `fit_stats`), `R/table_regression_robust.R` (aide, section
plm), l'article des modèles pris en charge. Tests :
`test-regression_frame_plm.R` (section 7), une fixture `plm_weighted`
(within, poids constants par individu) dans `helper-class-fixtures.R`
avec sa ligne dans `test-registry_vcov.R`, le message de
`test-rows_zero_weights_counts.R`.

## Laissé à Amal

- CR0 et CR1 d'un within pondéré avec les ddl de Satterthwaite du LSDV
  pondéré, et CR2 et CR3 de ce LSDV : deux réponses défendables, refus
  gardé.
- Les R² de Stata `between_r2` et `overall_r2` sous poids, faute
  d'étalon.
