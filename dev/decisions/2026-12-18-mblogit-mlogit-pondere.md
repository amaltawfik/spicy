# ADR 2026-12-18 — mblogit sans effets aléatoires, mlogit pondéré dit dans la note

**Statut** : points 8 et 9 de `dev/_source/2026-12-18/decisions_amal_1218.md`,
approuvés par Amal le 18 décembre 2026. Lot `multi`, à relire par Amal
(texte de la note du point 8 en anglais et en français).

## Point 9. `mclogit::mblogit()` sans effets aléatoires

### Contexte

Un ajustement `mblogit()` était refusé par son nom depuis le 17.12
(`.inherited_subclass_reason()`). Dans la 0.14.1 publiée, il s'arrêtait
sur « missing value where TRUE/FALSE needed » dans le cadre de `lm`, sa
classe héritée (rejoué sur `spicy-wt-v0141`). Sans effets aléatoires,
`mblogit()` ajuste par IWLS le logit multinomial à catégorie de référence
de `nnet::multinom()`. La fiche d'instruction
(`dev/_source/2026-12-17/specs/mblogit.md`) le vérifiait à 6e-6 près.

### Décidé

- **Cadre propre** `as_regression_frame.mblogit()`
  (`R/regression_frame_mblogit.R`, environ 300 lignes avec les
  commentaires). Les lignes sont celles de `multinom` : un bloc par
  catégorie non de référence, préfixes « catégorie: terme », lignes de
  référence des facteurs, z de Wald. Les catégories en colonnes par
  défaut, mêmes jetons, même titre, même note.
- **Lecture de l'objet.** La matrice des coefficients est `fit$coefmat`,
  les erreurs types viennent de `vcov()` par la clé « catégorie~terme ».
  Les catégories sont les lignes de `fit$D` et la référence sa ligne de
  zéros : après `mclogit::rebase()` la référence n'est plus le premier
  niveau (rejoué : la note dit « Reference outcome: not.work » et les
  coefficients égalent ceux de la réponse réordonnée à 3e-15). Les
  fonctions des facteurs de la voie lm lisent les noms de `coef()`, qui
  portent la catégorie : elles reçoivent un substitut nommé par terme
  (`.mblogit_term_shim()`).
- **Statistiques d'ajustement.** n compte les lignes de poids positif,
  comme pour `multinom` (une ligne d'une réponse en matrice est une
  observation). La log-vraisemblance est celle de `logLik()`. L'AIC, le
  BIC et la déviance sont pris sur −2 logLik, avec la somme des poids ou
  des effectifs pour n du BIC : c'est ce que donne `nnet`. Écart avec
  mclogit, mesuré : pour une réponse en matrice, `AIC()`, `BIC()` et
  `deviance()` de mclogit partent de la déviance au modèle saturé (AIC
  66,66 contre 3498,08 sur `MASS::housing`), alors que la
  log-vraisemblance est la même. Le tableau garde la convention de
  `multinom`, identique pour les deux formes de réponse. Le modèle nul
  des pseudo-R² est en forme close (fréquences marginales), égal à
  `logLik(mblogit(y ~ 1))` (−1824,43881052 sur housing pondéré).
- **Non-convergence.** `mblogit()` avertit et garde `fit$converged`. Le
  cadre pose la note et l'avertissement `spicy_nonconvergence` des
  autres classes, avec le remède `mclogit.control(maxit =)`, essayé.

### Capacités, chacune vérifiée ou refusée

| Capacité de `multinom` | mblogit | Étalon ou raison |
|---|---|---|
| Coefficients, erreurs types, z, IC | oui | `nnet::multinom()` : 6,6e-8 et 2e-8 en relatif (reltol 1e-12) ; `summary()` de mclogit |
| Catégories en colonnes | oui | noms de colonnes et lignes égaux au tableau de `multinom` |
| AME | oui | `multinom` dans spicy, et `marginaleffects::avg_slopes(multinom, type = "probs")` seul : 1e-9 et 4e-8 |
| `exponentiate` | oui | exp(B) et exp(B) × SE (méthode delta) |
| Statistiques d'ajustement (8 jetons) | oui | `multinom` et calcul à la main de McFadden et Nagelkerke |
| Poids, poids nuls | oui | `multinom` pondéré ; ajustement sans les lignes de poids nul (écart 0) |
| Réponse en matrice d'effectifs | oui | égale à la réponse facteur pondérée, n = 24 lignes |
| `subset`, `NA`, `na.exclude`, ajustement dans une fonction | oui | ajustement sur les données nettoyées, AME compris |
| Réponse binaire | oui | `glm(binomial)` : 3e-15 |
| `nested = TRUE` | oui | 2 (ll1 − ll0) = 70,974953 à 10 ddl, égal à `multinom` |
| `df =` nombre | oui | `.REG_DF_NUMBER` ; p sur t à 30 ddl rejoué |
| Variances robustes (CR1, HC*) | refusées | `sandwich::estfun()` et `vcovCL()` passent par la méthode `lm` (fiche, section 3) ; le message renvoie à `nnet::multinom()` pour CR1 |
| `standardized` | refusé | comme `multinom` (`standardise_refit = FALSE`) |
| `table_regression_uv()` | sans objet | n'ajuste que lm, glm et coxph, comme pour `multinom` |
| `dispersion =` | refusé | quasi-vraisemblance : variance multipliée par phi, logLik et AIC sans valeur de vraisemblance, aucun étalon. Sur données individuelles, `dispersion = TRUE` échoue dans mclogit lui-même (« dims [product 90] do not match the length of object [53] »). Remède essayé : réajuster sans `dispersion`. |
| Effets aléatoires (`mmblogit`) | refusés par leur nom | inchangé ; le cadre appelle aussi `.refuse_inherited_subclass()` pour un appel direct |
| `mclogit()` (logit conditionnel) | refusé | inchangé |

Options pesées pour les variances robustes : un score écrit à la main
(15 lignes, égal à `vcovCL(multinom)` à 1,8e-6 selon la fiche) demandait
des lignes dans `R/vcov.R`, hors du lot, et un étalon de plus. Refusé
dans cette première version, avec le remède qui marche (le même modèle
par `nnet::multinom()`).

### Lignes hors des fichiers du lot

mblogit hérite de `lm` : six tests de classe de l'orchestrateur le
prenaient pour un modèle linéaire. Chaque ligne ajoute `mblogit` à côté
de `multinom` ou l'exclut de `lm` :

- `R/regression_multinom_layout.R` : `cls`, la porte des colonnes ;
- `R/table_regression.R` : défaut des statistiques (`any_multinom`),
  `any_lm_only`, refus de `standardized = "pseudo"` ;
- `R/regression_validate.R` : `lm_only_flags` (jetons de pseudo-R²) et
  `any_ols` (jetons de R² en colonne) ;
- `R/regression_nested.R` : `rides_lrt_path()`, sinon la paire passe
  par les moindres carrés et le Δχ² manque ;
- `R/globals.R` : plancher `mclogit = "0.9"`.

Plancher : 0.9, où sont arrivés `rebase()` et les méthodes de
`dispersion =` (NEWS de mclogit, lu, non vérifié par exécution). Version
testée : 0.9.15.

## Point 8. mlogit pondéré : la note le dit

### Mesure rejouée

`mlogit::Fishing`, poids 1, 2, 3 par situation de choix, mlogit 2.0-0.
Le hessien de mlogit égale le hessien non pondéré recalculé à la main
(écart relatif 1e-17). Erreurs types de mlogit sur celles de
l'information de Fisher pondérée exacte, poids ramenés à une moyenne de
1 : 0,9948 ; 0,9982 ; 0,9886 ; 0,9887 ; 1,0139 (−1,1 % à +1,4 %).
L'information exacte égale celle des situations répétées w fois, à
√(moyenne des poids) près (1,414214, écart 1e-6).

### Décidé

- La note d'un mlogit dont un poids diffère de 1 dit : « The weights are
  rescaled to a mean of 1. » Quand les poids varient, elle ajoute :
  « The standard errors use the unweighted Fisher information and are
  approximate. » Français : « Les poids sont ramenés à une moyenne de 1. »
  et « Les erreurs standards reposent sur l'information de Fisher non
  pondérée et sont approchées. »
- Des poids constants autres que 1 gardent la première phrase seule :
  l'ajustement est alors celui sans poids, erreurs types exactes, mais
  des poids de fréquence n'y comptent pas les cas (vcov égale au modèle
  sans poids à 1e-8 pour des poids de 2).
- La phrase passe par `extras$panel_note`, que
  `build_panel_footer_block_from_frames()` lit pour toute classe ;
  aucune ligne dans `R/regression_titlefooter.R`. Elle suit la phrase
  « Weights: w. ».
- Un refus aurait été disproportionné (décision d'Amal).

## Étalons

`tests/testthat/test-mblogit.R` (9 tests) : tout ce qui précède contre
`nnet::multinom()` (coefficients 1e-6, inférence 1e-3), valeurs à la main
fixées à 1e-6 (log-vraisemblance −207,732796084, McFadden 0,169886578323,
Nagelkerke 0,324652450232, LRT 70,974953253161, McFadden pondéré
0,0489996577779), tests métamorphiques (NA, `subset`, `na.exclude`,
ajustement dans une fonction, poids nuls), refus et remèdes.

`tests/testthat/test-mlogit_weights_note.R` (2 tests) : information
pondérée calculée à la main ; sentinelles qui se sautent si mlogit pondère
son hessien ou cesse de normaliser ses poids, avec la marche à suivre.

Les erreurs standards d'AME ne sont pas figées (règle CI n° 4) : elles
sont comparées à `marginaleffects::avg_slopes(set_modeldata(fit, data),
newdata = data)` calculé dans le test, à 1e-8. Les balayages de
fixtures reçoivent une fixture `mblogit` (`helper-class-fixtures.R`),
un oracle d'AME dans `test-ame_registry_guard.R`, et une entrée dans
`test-df_argument.R` (`df = Inf` ne change rien),
`test-regression_outcomes_fitted.R` (refus : une ligne par catégorie)
et `test-rows_na_exclude.R`.

## Ajout du coordinateur : `nnet::multinom(summ = )`

Mesuré sur la base et sur la 0.14.1, Womenlf et housing : `summ = 0`
passe, `summ = 1`, `2` et `3` échouent tous (« indice hors limites ») et
`summary()` de nnet 7.3-21 échoue lui-même sur ces ajustements.
`summ = 2` groupe les 263 lignes de Womenlf en 75 lignes pondérées ; les
coefficients diffèrent de ceux sans `summ` de 2e-12.

Décidé : refus nommé à l'entrée de `as_regression_frame.multinom()`,
classe `spicy_unsupported`, pour toute valeur de `summ` autre que 0 (lue
dans l'appel, ou à défaut par l'écart entre les lignes du cadre et celles
des valeurs ajustées). Remède essayé : réajuster sans `summ`, les
estimations sont les mêmes. Test : `tests/testthat/test-multinom_summ.R`.
`R/vcov.R` n'est pas touché.

Ordre mesuré avec `cluster` : `table_regression(fit_summ, vcov = "CR1",
cluster = ...)` s'arrête sur le contrôle de longueur de `cluster`
(vecteur : « has length 263 but the model requires length 132 » ;
formule : « gives 263 values ... the model used 132 rows ») avant
d'atteindre le refus d'entrée du cadre.

Intégration du 19.12 : le refus est aussi appelé par
`.refuse_out_of_scope_model()`, avant la résolution des arguments. Il
passe donc avant le contrôle de longueur de `cluster`, pour une formule,
un nom ou un vecteur (`test-cluster_merMod_and_refusals.R`). Le texte que
le lot divers ajoutait à ce contrôle est retiré.

## Héritage de « lm » (relecture du coordinateur, 19.12)

Un mblogit porte la classe `c("mblogit", "mclogit", "lm")`. Balayage
de `R/` (tests `inherits(., "lm")` sur une ou plusieurs lignes,
`LEAST_SQUARES_CLASSES`, prédicats, génériques internes) :

- exclus pour mblogit : `lm_only_flags` et `any_ols`
  (`regression_validate.R`), `any_multinom`, `any_lm_only` et le
  contrôle de `standardized = "pseudo"` (`table_regression.R`),
  `rides_lrt_path()` (`regression_nested.R`), le layout en colonnes
  (`regression_multinom_layout.R`), et `.term_test_facts()`
  (`regression_validate.R`), où le mblogit était pris pour un lm :
  `partial_chi2` renvoyait « not defined for `lm` models, use
  partial_f », remède lui-même refusé (trouvé par le balayage des
  remèdes de `test-refusal_messages.R`). Il reçoit maintenant le refus
  du multinom.
- sans effet : `table_regression.R` lignes 2563 et 2578 (`is.list()` et
  pas lm : un mblogit seul y reste un modèle, comme voulu) ;
  `vcov.R` 520 (bootstrap et jackknife, que le registre refuse avant) ;
  `abort.R` 1237 (réponse gardée, atteinte seulement avec `cluster`,
  refusé avant) ; `regression_frame_stan.R` 288 (Stan seulement) ;
  `.reg_vcov_class()` et le registre lisent `class(fit)[1L]` ; le seul
  générique interne est `as_regression_frame()`, qui a sa méthode.
- test de fond : « every argument gives the multinom table or the
  multinom refusal » dans `test-mblogit.R`, 16 appels acceptés et 19
  refusés, avec `inline()`.

## Règle 6

Dans `R/` : la seule comparaison de flottants est `fit$phi` à 1, valeur
littérale que `mclogit.fit()` affecte quand `dispersion = FALSE`
(`else phi <- 1`), et non un calcul. Dans les tests : chaque comparaison
entre deux chemins porte l'écart mesuré sous Windows et une tolérance au
moins cent fois plus large (estimations contre nnet 1e-4 pour 6,2e-7 à
1,4e-6 ; inférence du tableau 1e-2 pour 2,8e-4, p 5e-2 pour 4,5e-4) ; la
comparaison avec `avg_slopes()` sur le même objet reste à 1e-8 ; le
`expect_false(all.equal(AIC))` devient un écart de plus de 1000
(66,66 contre 3498,08) ; la sentinelle mlogit compare 1,4e-2 à un seuil
de 1e-4.
