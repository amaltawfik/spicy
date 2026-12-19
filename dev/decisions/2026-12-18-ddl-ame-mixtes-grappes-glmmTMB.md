# ADR 2026-12-18 : ddl de l'AME d'un modèle mixte, `df = "clusters"` d'un glmmTMB sans `cluster`

**Statut** : points 10 et 12 de la liste du 18.12 (`dev/_source/2026-12-18/decisions_amal_1218.md`), approuvés par Amal, mis en œuvre le 18.12. Pour le point 10, la proposition classe par classe a été retenue par le coordinateur le même soir, avec ses précisions.

## Point 12. `df = "clusters"` sur un glmmTMB sans `cluster`

### Décision

Sous `vcov = "CR0"` ou `"CR1"`, sans `cluster` :

- un glmmTMB qui n'a qu'un facteur de groupement prend G − 1 ddl, G étant le nombre de groupes de ce facteur, la grappe par défaut de son sandwich. G se compte sur les lignes qui portent une observation : un groupe dont toutes les lignes pèsent 0 ne compte pas, un niveau vide non plus (règle des lots du 17.12, `.glmmTMB_cluster_count()`, partagée avec le facteur G/(G − 1) de CR1) ;
- un glmmTMB qui en a plusieurs (croisés, emboîtés, ou un autre facteur dans la partie `zi` ou `disp`) est refusé par un message de classe `spicy_unsupported` qui nomme les facteurs et demande `cluster`.

Une pente aléatoire garde un seul facteur. Un modèle sans effet aléatoire exige toujours `cluster`, comme sa variance. Sous la variance classique, le refus dit que CR0 et CR1 suffisent, sans `cluster`.

L'emboîté est refusé alors que le sandwich prend par défaut le facteur le plus grossier : c'est la décision d'Amal, qui veut que l'utilisateur dise sur quelle variable se compte G quand le modèle en a plusieurs.

### Code

`R/vcov_glmmTMB.R` : `.glmmTMB_cluster_count()` (sorti de `.glmmTMB_cluster_robust_vcov()`, sans changement de calcul) et `.glmmTMB_df_cluster_groups()`. `R/table_regression_models.R` : le prédicat `"vcov by clusters"` tient pour un glmmTMB à un facteur. `R/regression_df.R` : le refus qui nomme les facteurs, et le compte dans `.resolve_df_value()`. Aide de `df` (`R/table_regression.R`) et de `?table_regression_mixed`.

### Avant, après (rejoué, `probe12.R` du scratchpad)

| Cas | Base 763ce4c8 | Après |
|---|---|---|
| sleepstudy `(1 \| Subject)`, CR0 ou CR1 | refus « needs a variance computed by clusters » | t(17), égal à `cluster = ss$Subject` |
| pente aléatoire `(Days \| Subject)` | refus | t(17) |
| `zi = ~mined`, `(1 \| site)` | refus | t(22) |
| sujet de poids nul ; niveau vide et sujet tout `NA` ; `subset` | refus | t(16) |
| croisé `(1 \| plate) + (1 \| sample)` | refus générique | refus qui nomme `plate` et `sample` |
| emboîté `(1 \| batch/cask)` | refus générique | refus qui nomme `cask:batch` et `batch` ; `cluster = ~batch` donne t(9) |
| `zi = ~(1 \| spp)` ou `disp = ~(1 \| spp)` | refus générique | refus qui nomme `site` et `spp` |
| sans effet aléatoire | refus, « needs a variance computed by clusters » | refus qui dit la cause : sans effet aléatoire, CR1 n'a pas de facteur à compter ; « Pass `cluster` » |

La 0.14.1 n'a pas d'argument `df` : rien à annoncer comme correction.

### Étalons

`tests/testthat/test-df_clusters_glmmTMB.R` : le tableau sans `cluster` égal, cellule par cellule (1e-10), à celui qui passe la grappe explicitement ; G compté à la main sur les données (`length(unique(...))` sur les lignes de poids positif et de réponse observée).

## Point 10. ddl de l'AME d'un modèle mixte : celui de son contraste

### Décision

L'AME est le contraste L'b de sa ligne du jacobien. Là où le package d'amont donne les ddl d'un contraste quelconque, l'AME prend ces ddl :

- lmerModLmerTest sous la variance du modèle : `lmerTest::contest1D(fit, L, ddf = "Satterthwaite")` ;
- mmrm, toutes méthodes : `mmrm::df_1d(fit, L)`, qui suit la méthode de l'ajustement ;
- lmer, lmerTest, lme et ivreg sous CR0 à CR3 : `clubSandwich::linear_contrast(test = "Satterthwaite")` avec la variance du tableau, la règle du lm sous CR* depuis le 2026-11-21.

Un lme sous sa propre variance garde le containment, le plus petit ddl des termes qui contiennent la variable (emmeans, vignette `models`, l. 304 à 306, mode `"containment"`), avec sa phrase de note. gls, glmmTMB, glmer et clmm ont un seul ddl ou sont testés en z : rien ne change. Pour un modèle non linéaire en ses coefficients (glmer, glmmTMB non gaussien), le contraste serait le gradient de l'AME, mais aucune de ces classes n'a de ddl fini par contraste : la règle ne s'y applique pas.

Si l'amont échoue, ou si ses ddl ne sont pas finis, chaque AME reprend la règle du minimum. Un avertissement `spicy_fallback` nomme alors la classe, le message de l'amont et la règle appliquée, et la note garde la phrase « smallest df ».

### Mesure (sonde exécutée, `fev_data`, 537 lignes, 197 sujets, modèle additif)

| Classe | Avant : p de l'AME contre p du B, pire niveau | Après |
|---|---|---|
| lmerTest | VIS4 : 1,98e-65 contre 1,08e-65 | ddl égal à celui du B à 2e-7 près |
| lmer CR2 | VIS4 : 8,25e-37 contre 5,74e-37 | idem |
| mmrm Satterthwaite | VIS3 : 6,6e-35 contre 1,4e-37 | idem |
| mmrm Empirical | VIS3 : 8,2e-36 contre 6,4e-37 | idem |

Avec interaction (`FEV1_BL * ARMCD`), l'AME d'ARMCD a 201,3 ddl par la règle du minimum et 188,0 par son contraste sous lmerTest (189,9 contre 167,6 sous mmrm). Le minimum n'est donc pas une borne prudente.

### Code

`R/regression_ame.R` : `.compute_ame_rows_for_frame(jacobian = TRUE)` attache le jacobien de l'appel `avg_slopes()` aux lignes, lu avant toute ligne retirée et réaligné par terme, contraste et groupe. Une clé en double déclenche une erreur captée, donc le repli. `.ame_contrast_method()` choisit l'amont. `.ame_contrast_df_of()` l'appelle. `.ame_rows_contrast_df()` teste les lignes et fait le repli. Quand les ddl du contraste sont calculés, `.attach_ame_to_frame_coefs()` pose `attr(coefs, "ame_contrast_df")`. Les constructeurs de lmer, lme, mmrm et ivreg le copient dans `info$extras$ame_contrast_df`, et `.ame_min_df_applies()` rend FALSE quand il est vrai : la phrase « smallest df » disparaît, et celle des coefficients (Satterthwaite) vaut pour l'AME. Après un repli, le drapeau est absent et la phrase revient. La note ne déduit plus la règle des valeurs des ddl, qui ne différaient des ddl des coefficients que par le bruit du jacobien numérique. Aide de `?table_regression_mixed`.

plm (pooling, within, fd) sous CR0 à CR3 est couvert depuis l'intégration du 19.12. `.plm_robust_vcov()` rend avec ses ddl l'objet de clubSandwich et l'ajustement sur lequel il a été calculé (`club`). Le cadre les passe à `.attach_ame_to_frame_coefs(contrast_vc = )` et la méthode `"plm"` de `.ame_contrast_df_of()` appelle `linear_contrast()` dessus. Un pooling pondéré passe par son lm pondéré, comme ses coefficients. Mesure sur Grunfeld, `inv ~ value * capital`, CR2. Dans le modèle within, l'AME de `value` a 2,02 ddl et ses deux coefficients 2,33 et 3,66. En pooling elle en a 2,15, pour 2,03 et 3,12. Les ddl égalent ceux de `linear_contrast()` appelé dans le test sur le même jacobien (écart nul sur neuf configurations, dont une grappe hors index et un ajustement pondéré). Sans interaction, les ddl de l'AME sont ceux de son coefficient à 8,1e-7 près. lm_robust garde le minimum : estimatr n'a pas d'API de contraste.

### Ce que l'étalon peut fixer

L'erreur type de l'AME vient du jacobien numérique de marginaleffects : 1,6e-5 d'écart relatif pour un prédicteur continu, de 1e-8 à 6e-7 pour un niveau de facteur. Le p de l'AME ne peut donc pas égaler celui du B à 1e-8. Les tests (`test-ame_contrast_df.R`) vérifient trois choses. Les ddl de chaque AME sont ceux de l'amont appelé dans le test sur le jacobien que le tableau a employé (1e-8), et ce jacobien est celui de l'appel public `avg_slopes(set_modeldata(fit, data), newdata = data)` à 1e-2 près. Le p est recalculé depuis l'estimation, l'erreur type et les ddl de l'AME (1e-8). Pour le modèle additif, les ddl d'un niveau sont ceux de son B (1e-3, marge x100 sur le bruit mesuré sous Windows). Aucune erreur type d'AME n'est écrite.

### mmrm Kenward-Roger : ddl de Satterthwaite (lu, documenté)

Vignette `kenward.Rmd` de mmrm 0.3.19, section « One-dimensional shortcut », lignes 477 à 502 : pour un contraste à une ligne, ν = 2/(aᵀWa), « this is exactly the scalar Satterthwaite degrees of freedom based on the **unadjusted** variance ». L'erreur type et la statistique gardent la variance ajustée Φ_A, « Consequently, their tests and confidence intervals can differ from Satterthwaite even when their scalar degrees of freedom agree ». L'aide de `df_1d()` ne dit rien de plus. Le comportement est documenté : pas de signalement amont. Lu par R (`readLines(system.file("doc", "kenward.Rmd", package = "mmrm"))`), la bibliothèque étant hors du périmètre de lecture directe.
