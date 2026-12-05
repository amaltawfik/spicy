# ADR 2026-11-21 : la loi de référence du test d'un AME

**Statut** : décision d'Amal du 2026-11-21, mise en œuvre le même jour, branche `lot-ame-reference`.

## Mesure

Dans un modèle linéaire, l'AME d'un prédicteur est son coefficient. Le tableau leur donnait deux tests différents pour plusieurs classes. Sur `y ~ x + z`, n = 24 :

| Ajustement | Coefficient | p | AME avant | p |
|---|---|---|---|---|
| `lm()`, `glm()` gaussien, `feols()` | t(21) | .078 | t(21) | .078 |
| `rms::ols()`, `nlme::gls()`, `AER::ivreg()`, `lm_robust()` et `iv_robust()` classiques | t(21) | .078 | z | .063 |
| `lm_robust()` HC2 | t(21) | .038 | z | .027 |
| `nlme::lme()` | t(16) | .082 | z | .063 |

marginaleffects teste en z par défaut (`df = Inf`). spicy ne lui passait des degrés de liberté que pour `lm`, `glm`, fixest et les plans d'enquête.

## Règle

L'AME est testé sur la loi de référence des coefficients dont il dépend.

1. Les coefficients partagent un nombre fini de degrés de liberté : l'AME est testé en t sur ce nombre.
2. Les coefficients ont des degrés de liberté différents (containment de `lme`, Satterthwaite de lmerTest, CR2 d'estimatr avec grappes) : chaque AME prend le plus petit parmi les coefficients dont il dépend. Pour un terme linéaire, on retrouve le test du coefficient.
3. Les coefficients sont testés en z : l'AME aussi.

La règle se pose dans `.attach_ame_to_frame_coefs()` (`R/regression_ame.R`), par où passent les AME de toutes les classes à cadre. `.ame_reference_df()` lit le `df` et le type de test des lignes de coefficient du cadre, `Inf` pour un z. Une seule valeur est passée à `avg_slopes(df = )`. S'il y en a plusieurs, `.ame_rows_min_df()` recalcule p et intervalle de chaque ligne à partir de l'estimation, de l'erreur standard et du plus petit `df`. L'erreur standard ne change pas.

Les coefficients dont un AME dépend sont ceux des termes qui contiennent sa variable (`assign` de la matrice du modèle et matrice `factors` des termes), dans un modèle linéaire en ses coefficients. Ce sont les colonnes non nulles du jacobien. Le jacobien numérique d'`avg_slopes()` ne sert pas à les trouver : son bruit (jusqu'à 1e-3 sur une colonne nulle, mesuré sur un `lme`) dépasse une vraie petite charge (7,8e-4 sur `poly(x, 2)2`). Hors modèle linéaire, tous les coefficients comptent.

Le chemin de `lm` (`df = "residual"`) et celui de `glm` (`.glm_wald_df()`) suivaient déjà la règle et ne changent pas. Le `df` explicite de fixest disparaît : la règle donne le même.

## Sources

emmeans, vignette `models` (`system.file("doc", "models.Rmd", package = "emmeans")`, lignes 304 à 306, emmeans 2.0.4), vérifiée :

> `"containment"` mode (for `lme` models) determines the degrees of freedom for the coarsest grouping involved in the contrast or linear function involved, so it tends to under-estimate the degrees of freedom.

Stata, manuel de `margins` (`https://www.stata.com/manuals/rmargins.pdf`, page 11, option `df(#)`), vérifié le 2026-11-21 :

> df(#) specifies that the t distribution with # degrees of freedom be used for computing p-values and confidence intervals. The default typically is to use the standard normal distribution. However, if the estimation command computes the residual degrees of freedom (e(df_r)) and predict(xb) is specified with margins, the default is to use the t distribution with e(df_r) degrees of freedom.

Stata ne passe en t que pour la prédiction linéaire `xb`. spicy va plus loin pour un `glm` à dispersion estimée, dont l'AME était déjà testé en t avant ce lot. Ce point n'est pas rouvert ici.

## Ne changent pas

- Un `lm()` ou un `glm()` sous `vcov = "CR*"` : l'AME garde ses degrés de liberté de Satterthwaite (contraste exact de clubSandwich pour `lm`, coefficient dominant pour `glm`) et la phrase « AME inference: t-test with Satterthwaite df. ».
- Les plans d'enquête : degrés de liberté du plan, passés explicitement.
- Les ajustements bayésiens : pas de test.
- Les classes en z : `glm` binomial et Poisson, `rlm`, `lmer` sans lmerTest, `glmer`, glmmTMB, ordinaux, multinomiaux, pscl, survie, `geeglm`, betareg, rms hors `ols`, `gam` non gaussiens.

## Classes qui bougent

Balayage des fixtures de `helper-class-fixtures.R` (240 observations), test et `df` de l'AME :

| Fixture | Coefficients | AME avant | AME après |
|---|---|---|---|
| `lm_robust`, `lm_robust` classique | t(238) | z | t(238) |
| `lm_robust_fe` | t(233) | z | t(233) |
| `iv_robust`, `ivreg` | t(238) | z | t(238) |
| `gls`, `ols`, `ols_xy`, `rq` | t(238) | z | t(238) |
| `gam` gaussien | t(237) | z | t(237), smooth compris |
| `lme` | t(233) | z | t(233) |
| `lme_contrasts`, `lme` avec interaction | t(231) | z | t(231) |
| `lmerTest::lmer(y ~ x + z + (1 \| g))` | t(7,04 ; 232,23 ; 233,29) | z | t(232,23 ; 233,29) |
| `lm_robust(clusters = id)` CR2 | t(46,21 ; 38,29 ; 49,81) | z | t(38,29 ; 49,81) |

## La note

Règle 1 : aucune phrase, celle des coefficients vaut pour les AME. Règle 2 : une phrase, attribuée au modèle dans un tableau de plusieurs modèles.

- « AME inference: t-test on the smallest df among the coefficients each effect depends on. »
- « Inférence sur les AME : test t sur le plus petit nombre de degrés de liberté parmi les coefficients dont dépend chaque effet. »

## Gardes

`tests/testthat/test-ame_reference_distribution.R` : balayage de propriété sur les fixtures (z donne z, un `df` partagé donne ce `df`, des `df` différents donnent un `df` pris parmi eux), liste fermée des quatre exceptions, étalons sur n = 24 (`ols`, `gls`, `ivreg`, `lm_robust` et `iv_robust` classiques contre `lm` et `avg_slopes(df = 21)`), `lme` contre `emmeans::emtrends(mode = "containment")` sur un prédicteur entre groupes seul et pris dans une interaction, lmerTest, la note en anglais et en français.

## Complément du 2026-12-05 : l'AME d'un `glm` sous variance groupée

**Statut** : décision d'Amal du 2026-12-05 sur la proposition du 2026-12-04 (option B, « contraste partout »), mise en œuvre le même jour, branche `lot-glm-cluster`.

Ce complément remplace, pour le `glm`, la première ligne de « Ne changent pas ». Sous `"CR0"` à `"CR3"`, le `lm` garde la règle du 2026-11-21.

### Mesure

Sous `vcov = "CR0"` à `"CR3"`, l'AME d'un `glm` prenait les degrés de liberté de Satterthwaite du coefficient de même nom. Deux défauts.

1. Une ligne sans coefficient de même nom était testée en loi normale : l'AME de `x` sous `poly(x, 2)` ou `ns(x, 3)`, les niveaux d'un facteur ordonné. Dans la simulation du dossier (logit, grappes dépendantes, 2 000 réplications par cellule), ces lignes couvrent entre 86,5 et 93,2 % pour un niveau nominal de 95 %. Sous CR2, les degrés de liberté du contraste donnent entre 93,5 et 95,0 %.
2. L'appariement par nom ignorait les autres coefficients dont l'AME dépend, ceux de `I(x^2)` ou de `d:x`.

Pour une ligne qui a un coefficient de même nom, les deux calculs se valent dans la simulation : les couvertures diffèrent d'un point au plus. Sous l'hypothèse nulle avec une corrélation intra-grappe de 0,30, le contraste rejette plus souvent dans un plan (7,5 et 8,3 % contre 5,6 et 6,6 %) et tombe plus près de 5 % dans un autre (5,0 et 5,1 % contre 3,8 et 3,3 %).

### Règle

L'AME d'un `glm` ou d'un `glm.nb` sous `"CR0"` à `"CR3"` est testé en t sur les degrés de liberté de Satterthwaite de son contraste de la méthode delta. Le contraste est la ligne du jacobien de l'AME par rapport aux coefficients. Il passe à `clubSandwich::linear_contrast(test = "Satterthwaite")` avec la variance et les grappes du tableau. C'est la règle du `lm`, où le contraste est exact.

`extract_ame_glm()` lit le jacobien par `marginaleffects::components(, "jacobian")` avant le retrait des lignes d'offset, et `.glm_ame_contrast_df()` rend un nombre par ligne d'AME. L'appariement par nom disparaît. `components()` date de marginaleffects 0.29.0, la version que `DESCRIPTION` exige déjà.

Si les degrés de liberté ne se calculent pas ou ne sont pas finis, la ligne est testée en loi normale et l'appel lève un avertissement de classe `spicy_fallback` qui nomme les termes concernés.

La note dit « AME inference: t-test with Satterthwaite df (delta-method contrast). », en français « (contraste par la méthode delta) ». Le qualificatif « dominant-coefficient approximation » disparaît.

### Ce qui bouge

Estimation et erreur standard ne changent pas. Degrés de liberté, p et intervalle changent. Sur le générateur simulé des tests (logit, 1 142 lignes, 40 grappes dont 8 informatives), sous CR2 :

| Ligne | Avant | Après |
|---|---|---|
| indicatrice 0/1 | t(7,6), p = 0,173 | t(6,8), p = 0,178 |
| `x1` | t(23,7), p = 0,003 | t(17,7), p = 0,005 |
| `x1` sous `poly(x1, 2)` | z, p = 0,0002 | t(23,5), p = 0,0011 |
| facteur ordonné, niveau médian | z, p < 0,0001 | t(31,4), p < 0,0001 |
| facteur ordonné, niveau haut | z, p = 0,0022 | t(15,8), p = 0,0075 |

Durée mesurée de l'appel à `linear_contrast()` : 2 à 6 % de celle du tableau (0,01 s pour 500 lignes et 25 grappes, 8,7 s pour 20 000 lignes et 2 000 grappes).

### Ce que les sources disent, et ne disent pas

Aucun texte ne fixe les degrés de liberté d'un effet marginal sous variance groupée. Bell et McCaffrey (2002, p. 179) écrivent pour les GLM : « Theorem 3 does not extend to GLMs because the weights are estimated from the data, and we have not investigated the properties of BRL in this context. » Les degrés de liberté de Satterthwaite d'un coefficient de `glm` sont donc déjà une heuristique, et ceux du contraste ont le même statut. Pustejovsky et Tipton (2018) les définissent pour un contraste linéaire fixe d'un modèle linéaire. Le choix repose sur la simulation, pas sur une démonstration.

Stata et marginaleffects testent ces effets en loi normale. La simulation l'écarte : 84 à 94 % de couverture selon le plan et la variance.

### Retouches du même lot

- L'AME d'un `lm` sous `"CR1S"` est testé en t à G − 1 degrés de liberté, comme ses coefficients. Il prenait les degrés de liberté de Satterthwaite, et un prédicteur avait deux p pour le même nombre (30 grappes : 23,1 degrés de liberté pour l'AME, 29 pour le coefficient). La note n'a plus de phrase sur l'AME : le libellé de la variance dit déjà t(G − 1).
- Un coefficient dont les degrés de liberté de Satterthwaite ne sont pas finis est testé en loi normale pour l'intervalle, la valeur p et le test déclaré. Seul l'intervalle l'était.
- Le message d'erreur de `vcov` cite `"CR1S"` parmi les valeurs admises, et une formule est renvoyée vers `vcov = "CR2", cluster = ~g`.
- L'aide de `table_regression()` donne la référence de Bell et McCaffrey (2002). Les commentaires qui attribuaient l'approximation à Pustejovsky et Tipton sont retirés.

### Gardes

`tests/testthat/test-ame_glm_contrast.R` : erreur standard contre `avg_slopes()` sous la variance de clubSandwich, degrés de liberté contre `linear_contrast()` sur le jacobien, interaction, `poly()`, facteur ordonné, `glm.nb`, Gamma, variable présente dans l'offset seul, ajustement pondéré, `ame_type` unit et sd, et le repli en loi normale avec son avertissement.
