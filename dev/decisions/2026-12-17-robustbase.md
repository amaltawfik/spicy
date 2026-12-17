# ADR 2026-12-17 — lmrob() et glmrob() dans table_regression()

**Statut** : lot du 17 décembre 2026 (branche `lot-robust-1217`), décidé
sous délégation selon le brief `dev/_source/2026-12-17/briefs/robustbase.md`,
à relire par Amal. La fiche technique est
`dev/_source/2026-12-17/specs/robustbase.md`.

## Contexte

`robustbase::lmrob()` donnait jusqu'ici un tableau par le chemin de
repli, sans titre juste ni loi juste. `robustbase::glmrob()` héritait de
`glm` et plantait (« argument of length zero » pour la méthode BY, qui
ne garde pas de famille). Le lot donne aux deux classes une méthode
`as_regression_frame()` propre, dans la famille « Linear and generalized
linear », à côté de `MASS::rlm()`.

## Décisions

### 1. Deux cadres, lus dans l'ajustement, jamais réajustés (D2, D8)

- Nouveau fichier `R/regression_frame_robustbase.R` (483 lignes). Les
  lignes viennent de `summary()` et sont appariées par nom : un
  coefficient aliasé garde sa ligne, vide.
- `lmrob` : t sur n − p, la loi de `summary.lmrob()`. `df` accepte `Inf`,
  un nombre et `"residual"`.
- `glmrob` : z, comme `summary.glmrob()`. `df` accepte `Inf` et un
  nombre. `"residual"` est refusé : l'objet n'a pas de ddl résiduels.
- spicy ne réajuste jamais un `lmrob` : son étape S tire des
  sous-échantillons au hasard. D'où le refus de `standardized = "refit"`,
  du bootstrap et du jackknife.

### 2. Titres (D3)

- `control$method` dit l'estimateur : « S » donne « Robust linear
  regression (S-estimator) », une chaîne qui commence par S ou MM
  (« SM », « SMDM », « MM ») donne « (MM-estimator) ».
- `glmrob` : « Robust <famille> regression » (« Robust logistic
  regression », « Robust Poisson regression »…), en français
  « Régression <famille> robuste ».
- `MASS::rlm(method = "MM")` prend « (MM-estimator) ». La 0.14.1 publiée
  l'imprimait « (M-estimator) » (vérifié par
  `git show v0.14.1:R/regression_frame_MASS.R`, ligne 266) : c'est une
  correction à annoncer.

### 3. Note de l'estimateur (D4)

Une phrase nouvelle, après le bloc GEE : « Estimator: bisquare psi, 95%
efficiency, 50% breakdown point. »

- L'efficacité n'est dite que pour la constante de réglage par défaut de
  la fonction psi (comparée à `robustbase::.Mpsi.tuning.default()`).
  `lmrob.efficiency()`, non exportée, rend 0,95 pour chacune des sept
  fonctions à leur constante par défaut (exécuté).
- Le point de rupture est `control$bb` pour une chaîne qui commence par
  une estimation S.
- `glmrob` Mqle : « Huber psi, tuning constant 1.345 », plus « observations
  also weighted in the covariate space » quand `weights.on.x` fait varier
  `w.x`. Les autres méthodes nomment leur estimateur dans le libellé de
  la variance (« classical (Bianco-Yohai) », « (MT-estimation) »).
- La fonction psi de `rlm` s'affiche avec les mêmes clés.

### 4. Statistiques d'ajustement (D5)

- Jetons nouveaux `r2_robust` et `adj_r2_robust`, lus dans `summary()`
  (R² robuste de Renaud et Victoria-Feser 2010), par défaut pour `lmrob`.
- `n_outliers` (poids de robustesse < 0,1/n, les poids a priori nuls
  exclus) et `sigma` (échelle robuste) sur demande.
- La règle des valeurs aberrantes est fixe, non lue dans
  `control$eps.outlier` : le libellé de la ligne la nomme. Un utilisateur
  qui a changé `eps.outlier` lit le compte de la règle par défaut. Point
  laissé à Amal.
- `glmrob` : n seul. AIC, BIC, log-vraisemblance, déviance, R² de
  déviance, pseudo-R² et `rmse` sont refusés avec la raison (une perte
  bornée, ni vraisemblance ni somme des carrés).
- `broom::glance()` gagne `r.squared.robust`, `adj.r.squared.robust` et
  `n.outliers`.

### 5. Variance (D8)

La matrice de l'ajustement seule (`.vcov.avar1` par défaut, `.vcov.w`
pour KS2014 et l'estimateur S). HC* : pas de fonction de score pour ces
estimateurs dans sandwich. CR* : clubSandwich n'a pas de méthode et
calculerait la variance d'un ajustement pondéré des moindres carrés.
Bootstrap et jackknife : spicy ne réajuste pas. Chaque refus porte sa
raison (classe `spicy_unsupported_vcov`).

### 6. Tests emboîtés (D6)

Refusés : une hiérarchie d'ajustements robustes n'a ni rapport de
vraisemblance ni F. Le refus de `rlm` est généralisé aux trois classes
(`.ROBUST_M_CLASSES`). Le test de Wald robuste d'`anova.lmrob()` (étalon
O6 de la fiche) reste pour une version suivante.

### 7. Non-convergence (D7)

- `glmrob` : `converged` (ou `convergence` pour BY) à FALSE donne la note
  et l'avertissement de l'ADR du 12.12, avec le remède propre à la méthode
  (`glmrobMqle.control()`, `glmrobMT.control()`, `glmrobBY.control()`).
- `lmrob` : la règle du 12.12 imprime les estimations d'un ajustement non
  convergé avec une note. Elle ne couvre pas ce cas : un `lmrob` non
  convergé garde des coefficients nuls et des erreurs standard toutes
  manquantes (`summary.lmrob()` les blanchit). Un tableau de zéros et de
  tirets n'est pas un résultat. Il est donc **refusé** (classe
  `spicy_unsupported`), avec le remède « Raise `max.it` in
  `control = lmrob.control()` and refit. » Un `lmrob` à
  `converged = FALSE` qui garde ses erreurs standard suit la règle du
  12.12 (note et avertissement).

### 8. AME et exponentiation

- AME par marginaleffects pour `lmrob`, `glmrob` Mqle et MT. Refus pour
  BY et WBY, qui ne gardent ni valeurs ajustées ni `predict()`.
- `predict.lmrob()` sans `newdata` rend fitted·sqrt(w) sur un ajustement
  pondéré (défaut de robustbase) : le contrôle des données de l'AME lit
  `fitted()` pour `lmrob`, sinon tout AME pondéré était refusé à tort.
- L'erreur standard de l'AME d'un `lmrob` vient d'une dérivée numérique
  de marginaleffects (pas de méthode `set_coef` pour la classe) : 0,43101
  pour 0,43129 sur coleman, 0,4312868 avec la dérivée de Richardson.
  Écart sous l'arrondi affiché, laissé.
- `exponentiate` sur `glmrob` passe par les gardes de lien de `glm` (OR,
  IRR, MR ; ignoré sur un lien identité avec avertissement).

### 9. Plancher de version (D10)

robustbase (>= 0.99-7), la version exécutée. Le NEWS de robustbase
commence à 0.92-8 et ne date ni le R² robuste de `summary.lmrob()`, ni
la méthode MT, ni l'export de `.Mpsi.tuning.default()`. Aucun plancher
plus ancien n'est établi.

### 10. Ce qui n'est pas fait (D9)

AIC, BIC et log-vraisemblance de `rlm` restent (changement cassant,
décision d'Amal). Pour les retirer : la cellule `.REG_FIT_STATS["rlm"]`
de `R/table_regression_models.R`, les `fit_stats` de `.rlm_info()` dans
`R/regression_frame_MASS.R`, la raison de refus de
`.reg_token_domain_reason()` (ajouter `"rlm"` au test `robust`), les
tests qui lisent ces jetons pour `rlm`
(`test-fit_stats_requested_rows.R`, `test-regression_frame_MASS.R`) et
une ligne de NEWS. Environ 15 à 25 lignes.

### 11. Remèdes des refus

Les messages de refus hérités de `glm` proposaient à un `glmrob` ce qu'il
n'a pas : McFadden pour `r2_deviance`, `partial_chi2` pour les tailles
d'effet partielles, CR2 pour `vcov = "CR1S"`, aucune raison pour `r2`,
`f2` ou `omega2` en statistique d'ajustement. Chacun reçoit la raison
robuste. Le refus de `partial_eta2` et des jetons voisins sans test de
terme à proposer dit maintenant « Drop the token », ce qui corrige aussi
`rms::lrm()`, à qui l'on proposait `partial_chi2`, refusé pour lui.

## Revue des 39 tests `inherits(x, "glm")`

Un `glmrob` a désormais son propre cadre : les chemins de `glm` qui
lisent un cadre `lm`/`glm` ne sont plus atteints. Verdict pour chaque
test (ligne du worktree).

| Lieu | Ce qu'un `glmrob` y devient |
|---|---|
| glm_compute.R:380 `.glm_is_continuous()` | exclu explicitement (pas de famille continue à lire pour BY) |
| glm_compute.R:396 `.glm_carries_r2_deviance()` | exclu explicitement : pas de déviance |
| glm_compute.R:506 pseudo-R² | non atteint (le cadre glmrob ne les calcule pas) |
| glm_compute.R:767 Tjur | non atteint |
| glm_compute.R:1006 khi-deux partiel | non atteint : `partial_*` refusé avant |
| regression_ame.R:156 dispatch AME | voulu : `extract_ame_glm` (marginaleffects), étalon O8 vérifié |
| regression_ame.R:1932 contrôle des données | voulu : `linear.predictors` existe pour Mqle et MT ; BY refusé avant |
| regression_ame.R:1945 `.ame_guarded()` | faux (pas de `Design`) : sans effet |
| regression_convergence.R:189 | non atteint : branche `glmrob` placée avant |
| regression_extract.R:156, 206, 352, 379, 1418 | non atteints : chemin d'extraction du cadre lm/glm |
| regression_frame_lm.R:58 (commentaire), 311, 575, 698 | non atteints : cadre lm/glm |
| regression_frame_ordinal.R:1195 | commentaire |
| regression_frame_stan.R:288 | non atteint (cadre Stan) |
| regression_nested.R:625, 1162-1163 | non atteints : `nested` refusé dans la validation |
| regression_partial.R:461 | non atteint : `partial_*` refusé avant |
| regression_validate.R:606 | faux pour glmrob (pas `gam`) |
| regression_validate.R:1340 CR1S | voulu après correctif : `glmrob` exclu, il reçoit la raison robuste |
| regression_validate.R:2160 | exclu (`glm`) : rien |
| regression_validate.R:2190 étiquette de famille | voulu : `family()` lu dans un `tryCatch` (BY sans famille rend NULL) |
| regression_validate.R:2666, 3124 | `lm && !glm` : faux, rien |
| regression_validate.R:4028 R² de déviance | voulu après correctif : `glmrob` reçoit la raison robuste, plus le renvoi à McFadden |
| standardize_lm.R:604 | non atteint : `standardized` refusé |
| table_regression.R:2746, 3208 | `lm && !glm` : faux, rien |
| vcov.R:137, 257 (commentaire), 310 | non atteints : HC, CR, bootstrap refusés dans la validation |
| vcov.R:534, 694 | non atteints, même raison |

## Sources lues

`?lmrob`, `?glmrob`, `?lmrob.control`, `?summary.lmrob`, le code de
`lmrob.efficiency()`, `.Mpsi.tuning.default()`, `predict.lmrob()`,
`weights.lmrob()` (robustbase 0.99-7) ; le NEWS.Rd de robustbase.
Références à ajouter à `master.bib` (non ajoutées, DOI vérifiés à
doi.org et Crossref le 17.12) dans le rapport du lot.

## Étalons

Ceux de la fiche, section 6, en tests (`set.seed(0)`) : O1 coleman, O2
coleman KS2014, O3 starsCYG, O4 stackloss, O5 delivery, O7 carrots, O8
epilepsy (avec l'AME calculé à la main), O9 vaso (BY).
