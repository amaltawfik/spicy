# ADR 2026-12-05 : l'argument `df` de `table_regression()`

**Statut** : mis en œuvre le 2026-12-05 en deux lots, tous deux dans la 0.15. Le lot (a) ouvre `lm`, `glm`, `negbin` et `ivreg`. Le lot (b) ouvre toutes les autres classes qui ont un test de Wald. L'étendue et les mots viennent des choix d'Amal du 2026-12-05 (« Large, avec "residual" », « "clusters" », « Tout en 0.15, je lance »). Les conventions de détail ont été arrêtées sous délégation.

## Contexte

Le tableau choisit la loi de référence de chaque test d'après la classe du modèle et la variance : loi normale pour un `glm` à dispersion fixée, Student sur les ddl résiduels pour un `lm`, ddl de Satterthwaite sous `"CR0"` à `"CR3"`, Student à G − 1 ddl sous `"CR1S"`. Les logiciels ne s'accordent pas sur ces choix. Stata teste un logit groupé en z, SAS GLIMMIX teste un GLM sur les ddl résiduels, clubSandwich propose Satterthwaite. Qui devait reproduire un tableau publié, ou suivre la convention d'une revue, ne pouvait pas fixer la loi sans changer de variance.

## Décisions

1. **`df` fixe la loi, jamais l'erreur standard.** L'estimation, l'erreur standard et la statistique restent. La valeur p et l'intervalle sont recalculés. `df = Inf` ne rend donc pas le tableau d'`ivregress` de Stata, dont la variance n'a pas le facteur de petit échantillon d'`AER::ivreg()`. L'aide le dit.

2. **Valeurs.** `NULL` (défaut, rien ne change), `Inf` (loi normale), un nombre d'au moins 1, `"clusters"` (Student à G − 1 ddl), `"residual"` (Student sur les ddl résiduels, ceux de `stats::df.residual()`). Une liste donne une valeur par modèle et `NULL` y laisse un modèle au défaut. `"satterthwaite"` et `"kenward-roger"` ne sont pas des valeurs : ces mots restent libres.

3. **G se compte sur l'échantillon d'estimation.** Une grappe dont toutes les lignes sont écartées par une valeur manquante ne compte pas.

4. **Lignes couvertes.** Les lignes B, bêta et AME, et celles des blocs de seuils, d'échelle et de composantes. Gardent leur loi : les tests à plusieurs ddl (F partiel, khi-deux partiel, statistiques de changement de `nested = TRUE`), les composantes de variance, les lignes edf d'un terme lisse, les estimands de survie et les termes d'erreur d'un modèle de sélection.

5. **Honoré ou refusé, jamais ignoré.** Tout refus a la classe `spicy_unsupported` : modèle bayésien, modèle lu par `fallback`, intervalle de profil, bootstrap par percentiles, valeur que la cellule de la classe ne liste pas, valeur dont la condition ne tient pas pour l'appel. Le registre des capacités porte une cellule `df` par classe (`.REG_DF`), `table_regression_models()` la montre et un test balaie toutes les fixtures.

6. **La note dit toujours que la loi vient de `df`.** « P-values and CIs: normal distribution (set in `df`). », « P-values and CIs: t distribution with G − 1 = 47 df (set in `df`). ». Une seule phrase dit le test : sous `df`, le libellé de la variance `CR1S` perd « t(G−1) » et les phrases de Satterthwaite ne sortent plus. Quand le tableau montre aussi un test que `df` n'a pas fixé, la phrase donne sa portée : « P-values and CIs of the coefficients: … » ou « … of the coefficients and AME: … ». Depuis le lot du même jour, le sujet de cette phrase suit les colonnes affichées (`2026-12-05-note-inference-subject.md`).

7. **`"clusters"` vaut aussi sous un bootstrap ou un jackknife par grappes**, où G est connu. Choix fait sous délégation, à confirmer par Amal.

8. **Un seul point de recalcul.** `.apply_df_to_frame()`, à la frontière `as_regression_frame_validated()`, par où passent le tableau et les deux criblages. Une ligne exponentiée est ramenée à l'échelle du lien pour le calcul de ses bornes.

9. **Invariance exigée par classe.** Avec `df` égal à la loi que la ligne emploie déjà, le tableau sort identique, cellule par cellule. Une classe dont l'intervalle n'est pas « estimation ± quantile × erreur standard » refuse `df`.

10. **Sous `df`, les ddl de Satterthwaite ne sont pas calculés.** Les lignes que `df` teste de nouveau n'ont pas besoin de leurs ddl de Satterthwaite, le calcul coûteux d'une variance `"CR0"` à `"CR3"`. Un drapeau du package (`.df_state`, lu par `.df_in_force()`) est posé à la frontière avec `on.exit`, sur le modèle de `.ame_state` qui porte déjà `ame_type`. Il est lu aux quatre sites qui lancent `coef_test()` ou `linear_contrast()` pour les lignes B, bêta et AME : `.cr_coef_test()`, `standardize_algebraic_glm()`, `extract_ame_rows()` et `extract_ame_glm()`. Passer l'information par un argument aurait touché douze signatures. Sur un logit de 20 000 lignes et 2 000 grappes, le tableau prend environ 1 s sous `df = Inf` contre 4,5 s au défaut, et les tableaux sont identiques avant et après pour CR1 et CR2, au défaut comme sous `df = Inf`.

## Un défaut antérieur, corrigé à part

L'instruction du point 10 a montré que `coef_test()` était lancé une fois par coefficient, chaque appel calculant les ddl de tous les coefficients pour n'en garder qu'une ligne. Le défaut était dans la 0.14.1. Il est corrigé dans son propre commit : un appel par modèle, fait par la fonction qui boucle sur les coefficients et transmis à `compute_coef_inference(cr_test = )`. Pour un modèle de 5 000 lignes, 500 grappes et dix coefficients, le tableau prenait entre 5,4 et 7,7 s et prend entre 0,6 et 1,1 s (lm et logit, CR1 et CR2). Les lignes B sont identiques avant et après : erreur standard, ddl, valeur p et borne basse de l'intervalle.

## Ce que font les autres logiciels

Lu à la page dans les manuels de Stata 19 et de SAS, par deux lectures indépendantes (`dev/_source/2026-12-05/etalons/`, dossier ignoré par git). Les trois passages de Stata que cite la vignette ont été relus une troisième fois le 05.12.

- `regress` : t à N − k ddl, à G − 1 sous `vce(cluster)` ([R] regress, p. 2551).
- `logit`, `poisson`, `nbreg` : z, variance groupée comprise ([SVY] svy estimation, p. 111). La même page écrit que le t serait « strictly speaking » approprié et que l'écart ne compte qu'avec moins de 50 grappes. Le facteur de la variance est M/(M − 1) seul, le `CR1` de clubSandwich ([U] 20.22, p. 289).
- `glm` : z, sans option de passage en t ([R] glm).
- `ivregress` : z par défaut, t sous `small` ([R] ivregress, p. 1395).
- `margins` : loi normale, ou t quand la commande fournit des ddl résiduels, et `df(#)` pour la fixer ([R] margins, p. 1676).
- SAS GENMOD : loi normale. SAS GLIMMIX : `DDFM=RESIDUAL` par défaut pour un GLM, `DDFM=NONE` pour le z (p. 3870-3871).

## Étalons

Dans les tests : `lmtest::coeftest(df = )` et `coefci()`, `clubSandwich::coef_test()` et `conf_int()` en « naive-t » et en z, `marginaleffects::avg_slopes(df = )`.

Hors du package : cinq exemples imprimés des manuels de Stata refaits dans R (`regress` groupé, `logistic` groupé, `ivregress`, `margins`, `xtgee nmp` contre `regress`). Les rapports de cotes du `logistic` groupé collent à 1e-7 près et leurs erreurs standard à 1e-5 près. Pour `ivregress`, le rapport des erreurs standard vaut sqrt(N/(N − k)), comme attendu. Les jeux de données de Stata n'entrent ni dans le package ni dans ses tests.

## Gardes

- `tests/testthat/test-df_argument.R` : les étalons, l'invariance, les croisements (exponentiation en logit, en cloglog et pour un negbin, bêta, `p_adjust`, étoiles, `nested`, liste, criblages, sortie longue), G sur l'échantillon d'estimation, les notes en anglais et en français, les sept refus en cliché. Deux tests comptent les appels avec un témoin : `coef_test()` et `linear_contrast()` sont lancés sans `df` et ne le sont plus sous `df`.
- `tests/testthat/test-df_argument.R`, lot (b) : l'invariance sur 31 fixtures, un étalon par famille recalculé à partir de l'estimation et de l'erreur standard du modèle, la portée de la note en anglais et en français.
- `tests/testthat/test-registry_df.R` : chaque fixture du registre honore ou refuse `df` selon sa cellule, les lignes des blocs comprises. Un test dérive `"clusters"` de la colonne `vcov` et casse le jour où une classe gagne une variance par grappes sans que sa cellule `df` suive.
- `tests/testthat/test-family-parity.R` : `df` parmi les arguments que transmettent les deux criblages.
- `tests/testthat/test-cov-cluster-robust-df.R` : un seul `coef_test()` pour les lignes B d'un modèle sous CR2, avec des ddl égaux à ceux d'un appel direct.

## Lot (b) : les autres classes

Décisions prises sous délégation, à rapporter à Amal.

1. **`Inf` et un nombre : toute classe qui a un test de Wald.** Seuls les modèles bayésiens n'ont pas de cellule ouverte.

2. **`"residual"` : là où la classe ou son logiciel teste déjà sur des ddl résiduels.** `df.residual()` pour `lm`, `glm`, `negbin`, `ivreg`, `nls`, `ols`, `Glm`, `lm_robust`, `iv_robust`, `svyglm` et `gam`, où il vaut n moins les ddl effectifs. n − rang(X) pour `lmerMod`, `glmerMod`, `glmmTMB`, `lme` et `gls` : c'est la définition de `dfmethod(residual)` dans Stata ([ME] mixed, p. 479) et de `DDFM=RESIDUAL` dans SAS, et non le `df.residual()` de lme4, qui retranche aussi les paramètres de variance. n − p pour `rq`, `degrees_freedom(fit, "resid")` pour fixest, `param$df` pour `selection`. Refusé ailleurs (modèles ordinaux, multinomiaux, à deux parties, de survie, censurés, bêta, `rlm`, `lrm`, GEE) : l'utilisateur donne un nombre.

3. **`"clusters"` : dérivé de la colonne `vcov` du registre, sans jugement par classe.** La condition « vcov by clusters » vaut pour une classe qui prend une variance `CR*`, un bootstrap ou un jackknife par `cluster`. La condition « fit by clusters » vaut pour un ajustement qui porte ses grappes : l'`id` d'un `geeglm`, les `clusters` d'estimatr, le `cluster` de fixest, pour lequel G − 1 est `degrees_freedom(fit, "t")`, soit min(G_q) − 1 en groupement multiple, comme Stata. Un plan d'enquête refuse `"clusters"` : ses ddl sont ceux du plan.

4. **`rq` refuse `df` sous `vcov = "rank"`**, dont les intervalles n'ont pas d'erreur standard.

5. **Le raccourci `summary(fit, ddf = "lme4")` n'est pas gardé.** Le gain mesuré était inférieur à 5 % de la durée du tableau, sous le seuil de 20 % fixé avant la mesure. Sous `df`, le message qui conseille lmerTest ne sort pas.

Deux défauts trouvés en route et corrigés dans le même commit : un `lme` sous `CR*` avec `df` s'arrêtait sur une erreur faute de `df.residual()` (`R/vcov.R`), et les seuils d'un `polr` n'étaient pas testés de nouveau faute de colonne `is_ref` (`.df_rows()`).

Taille mesurée : 180 lignes ajoutées et 58 retirées dans `R/` hors registre et aide, contre 110 et 25 estimées avant de coder. S'y ajoutent 99 et 38 lignes dans le registre, 57 et 28 dans l'aide, 622 lignes de tests.

## Limites connues

- Un `coxph()` ajusté avec `cluster()` n'est pas reconnu comme portant ses grappes. `df = "clusters"` lui demande de passer `cluster` avec `vcov = "CR0"`, et le message de refus décrit les arguments de l'appel. Message corrigé le 2026-12-08, la limite reste (ADR 2026-12-08-defauts-connus).
- Pas d'étalon imprimé pour `dfmethod(residual)` : la définition est lue dans le manuel, et les tests recalculent la valeur p et l'intervalle dans R.
- Le `dfmethod(satterthwaite)` de `mixed` rend les ddl de pbkrtest et non ceux de lmerTest. `df` ne le reproduit pas.
