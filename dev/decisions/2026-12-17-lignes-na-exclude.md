# ADR 2026-12-17 — Un ajustement `na.exclude` se lit comme son jumeau `na.omit`

**Statut** : décidé sous délégation le 17 décembre 2026 (consigne du lot
« na.exclude », décisions N1 à N4), à relire par Amal.

## Contexte

Sous `na.action = na.exclude`, `residuals()`, `fitted()`, `weights()`,
`predict()` et `residuals(type = "dfbeta")` rendent un vecteur complété
de `NA`, une valeur par ligne écartée. Les sondes du 17.12
(`dev/_source/2026-12-17/rapports/rows_audit_{A,B,C}.md`) ont relevé ce
que cela cassait dans `table_regression()`, rejoué sur le code poussé et
sur la 0.14.1 :

- lm : les colonnes partielles faisaient échouer le tableau (« valeur
  manquante là où TRUE / FALSE est requis »). ω² et RMSE manquaient
  (0.14.1 : lignes omises sans un mot ; code poussé : refus). Tout CR*
  échouait (`clubSandwich::vcovCR()` ne retire les lignes que pour la
  classe `"omit"`).
- glm, negbin, brglmFit : `standardized = "refit"` retombait sur
  `"posthoc"` avec un avertissement qui accusait les fonctions de la
  formule, et les β changeaient. Bootstrap et jackknife échouaient.
- coxph, `vcov = "CR0"` : erreurs types et p en tirets, sans message.
- glmer, glmmTMB : la déviance manquait (`deviance()` rend `NA`).
- svyglm : un avertissement de R sur des longueurs non multiples.
- `table_regression_uv()` et `table_regression_outcomes()`, quand la
  session a `options(na.action = "na.exclude")` : leurs propres
  ajustements héritaient du défaut, et un CR1 échouait.

Huit traitements épars de `na.exclude` existaient déjà, un par colonne
qui l'avait rencontré.

## Décision

### N1. Un seul assistant, `.fit_as_omit()`

`R/regression_validate.R`, à côté de `validate_models_input()`. Il rend
une copie de l'ajustement dont tout `na.action` de classe `"exclude"`
est reclassé `"omit"`, comme `sandwich::sandwich()` le fait en tête de
fonction. Les indices ne changent pas, seul le remplissage disparaît.
Rien n'est touché quand la classe n'est pas `"exclude"` (l'objet rendu
est identique à l'entrée).

Emplacements, établis par exécution sur chaque fixture de
`tests/testthat/helper-class-fixtures.R` ajustée sous
`options(na.action = "na.exclude")` :

| Emplacement | Classes |
|---|---|
| `fit$na.action` et `attr(fit$model, "na.action")` | lm, glm, negbin, brglmFit, rlm, lmrob, glmrob, ivreg, rq, polr, clm, clmm, svyglm, gam, logistf |
| `fit$na.action` seul | nls, tobit, multinom, coxph, survreg |
| `attr(fit$model, "na.action")` seul | plm, zeroinfl, hurdle, betareg, flic, flac |
| `attr(fit$frame, "na.action")` | glmmTMB |
| `attr(fit@frame, "na.action")` | lmerMod, glmerMod |

lme et gls gardent `fit$na.action` (na.fail est écrit dans leurs
formals : l'option de session ne les atteint pas, l'argument oui).
Pas concernés : estimatr (`"omit"` toujours), fixest, mmrm, flexsurv,
selection (aucun `na.action`), rms (`"delete"`), svyolr (`"omit"`),
svycoxph et geeglm (l'ajustement échoue sous `na.exclude`), mlogit.

L'assistant lit les trois premiers emplacements de façon générique, sans
liste de classes. Le quatrième nomme `merMod`, la seule classe S4 que
spicy lit : tester la présence d'un slot demanderait le package methods,
que spicy n'importe pas.

### N2. Appliqué une fois, à l'entrée

- `validate_models_input()`, la porte de `table_regression()`, rend
  `lapply(models, .fit_as_omit)`.
- `.screen_fit()` (`R/regression_screen.R`), où
  `table_regression_uv()` et `table_regression_outcomes()` ajustent
  leurs modèles : ils prennent le `na.action` de la session.

Aucune autre fonction exportée ne reçoit d'ajustement (`inline()` reçoit
un tableau, `table_continuous_lm()` ajuste sur des lignes complètes).

Les réajustements que spicy construit depuis l'appel (refit
standardisé, tests partiels, bootstrap, jackknife, modèle nul, test des
effets aléatoires, estimands de survie) gardent `na.exclude` dans leur
appel. Le balayage les fait tous passer, avec l'option de session posée
pendant l'appel : aucun ne lit de vecteur complété dont la longueur
compte. Aucun assistant n'a été ajouté sur eux.

### N3. Les traitements épars

Mesure : couverture des fichiers `rows_na_exclude`, `cov-standardize_glm`,
`ame_re`, `nakagawa_r2`, `regression_uv` et `regression_outcomes`
(`tools/coverage.R`), plus lecture de chaque site.

Retirés, parce que plus rien ne leur passe un ajustement complété :

- `R/regression_ame_marginal.R`, `fitted_rows()` de `.ame_re_parts()` :
  la branche qui retirait les `NA` de `predict()` (lignes 319-320 avant,
  atteintes une fois par `test-ame_re.R`, plus du tout après). Le
  contrôle de longueur qui suit reste et refuse toujours des prédictions
  qui ne correspondent pas aux lignes.
- `R/regression_frame.R`, `.nakagawa_trials()` : le filtre `!is.na(w)`.
  Étalon ajouté : un glmer binomial à plusieurs essais par ligne donne le
  R² de Nakagawa de son jumeau.
- `R/standardize_glm.R`, `compute_menard_sd_y_star()` : le filtre
  `is.finite(eta_hat)` et son commentaire. Le garde `length < 2` reste
  (un ajustement d'une ligne). Son test passe par `.fit_as_omit()`.
  Les deux tests qui appelaient la fonction interne sur un ajustement
  `na.exclude` (`test-cov-standardize_glm.R`, section 5) deviennent un
  test par `table_regression()` contre le jumeau, avec la valeur à la
  main.

Gardés : les commentaires de `R/glm_compute.R` (607, 688) et de
`R/regression_partial.R` (1095) expliquent pourquoi le code lit
`fit$y`, `fit$prior.weights` ou `fit$fitted`, ce qui reste le bon choix.

Morts dans des fichiers d'autres lots, non édités (rapport) :

- `R/regression_ame.R` 638-646 (le retrait des `NA` des poids dans
  `.spicy_ame_fit_wts()`, couverture zéro après le changement) et le
  commentaire 604-607
- la phrase « a na.exclude fit pads » de la ligne 2140 et le filtre
  de la ligne 2176, qui ne retire plus rien
- `R/vcov_mgcv.R` 98-100 (le cas « na.exclude, appel direct »).

Laissé tel quel : un appel interne direct de `as_regression_frame()` ou
`as_regression_frame_validated()` sur un ajustement `na.exclude` lit
toujours les vecteurs complétés (erreurs types CR0 du coxph en `NA`,
déviance du glmer en `NA`). Aucun chemin public n'y mène sans passer par
l'entrée.

### N4. Rien d'autre ne change

La note « Rows with missing values removed: k » compte les mêmes
lignes : le test métamorphique compare la note mot pour mot.

## Options pesées

1. Reclasser à l'entrée (retenu) : 40 lignes dans `R/regression_validate.R`,
   commentaires compris, une ligne dans `.screen_fit()` et 20 lignes
   retirées des traitements épars. Un seul endroit à
   entretenir. Toute colonne future en profite.
2. Corriger chacun des neuf endroits trouvés : autant de correctifs que
   de colonnes et le dixième oubli au prochain ajout. Écarté.
3. Refuser `na.exclude` : un ajustement valide refusé alors que la
   lecture correcte est connue. Écarté.

## Étalons

- Métamorphique : `tests/testthat/test-rows_na_exclude.R`, une fixture
  par classe concernée (30 classes) plus lme, gls, un `re_test`, les
  estimands RMST et différence de risque d'un coxph, deux paires
  emboîtées, un glmer binomial à plusieurs essais par ligne. Le tableau long, les statistiques d'ajustement et la note
  du tableau `na.exclude` égalent ceux du jumeau `na.omit` à 1e-8, avec
  les mêmes avertissements, sous toutes les statistiques d'ajustement
  que le registre offre, les colonnes partielles, l'AME, le refit
  standardisé, chaque CR* admis, le bootstrap et le jackknife.
- Valeurs calculées à part, recalculées dans le test :
  - F partiel de `age:lwt` sur birthwt 1,3848 (`anova()` sur les
    données propres)
  - RMSE 698,1023 (`sqrt(mean(resid^2))`)
  - erreurs types CR2 de `clubSandwich::vcovCR()` sur l'ajustement
    propre
  - β du refit d'un glm logistique, refait à la main sur les
    prédicteurs centrés réduits
  - erreurs types CR0 du coxph 0,010317884 et 0,007131539
    (`coxph(cluster = grp)$var`)
  - déviance du glmer 152,7944 (somme des carrés des résidus de
    déviance), du glmmTMB 168,5973 (`deviance()` sur les lignes
    propres).
- L'objet de l'utilisateur garde sa classe `"exclude"` après l'appel.
