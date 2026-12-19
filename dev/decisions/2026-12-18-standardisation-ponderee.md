# ADR 2026-12-18 — Standardisation pondérée, RMSE pondéré, offset de formule et pentes aléatoires du réajustement

**Statut** : points 6 et 13 de `dev/_source/2026-12-18/decisions_amal_1218.md`,
approuvés par Amal le 18.12. Règles de pondération précisées par le
coordinateur le 18.12 au soir. Lot `std`, un worktree, rien de commité.

## Contexte

Un ajustement pondéré recevait des β calculés sur des écarts types non
pondérés, toutes méthodes et toutes classes (lm, glm, glm.nb, brglmFit,
mixtes, Stan), et un RMSE non pondéré. `lm.beta` et `effectsize`
pondèrent. Le réajustement standardisé échouait sur un offset écrit dans
la formule, et centrait les covariables des pentes aléatoires, ce qui
change le modèle quand la structure n'a pas d'ordonnée corrélée. Les
trois défauts sont dans la 0.14.1 (sorties rejouées sur
`spicy-wt-v0141`, identiques à la base `763ce4c8` pour les poids).

## Décisions

### 1. Écart type pondéré (point 6)

Un assistant, `.reg_wmoments()` (`R/weighted_stats.R`), deux règles :

- Règle générale : poids ramenés au nombre n de lignes de poids positif,
  dénominateur n − 1. C'est `.wtd_sd()` après remise à l'échelle,
  `lm.beta`, et les aweights de Stata. Le résultat ne dépend pas de
  l'échelle des poids.
- Exception (`.reg_trials_weights()`) : famille binomiale ou
  quasi-binomiale dont les poids a priori sont tous entiers. R les
  définit comme des nombres d'essais : dénominateur Σw − 1 sur les poids a
  priori, qui portent déjà les essais d'une réponse `cbind()`. Un
  ajustement groupé donne alors les β de ses lignes 0/1. Des poids
  binomiaux non entiers suivent la règle générale.

`.std_weights()` (`R/standardize_lm.R`) rend NULL quand l'ajustement n'a
pas de poids ou que toutes ses lignes de poids positif pèsent 1 : le
calcul d'avant est alors repris tel quel. Appliqué à `"posthoc"`,
`"basic"`, `"smart"`, `"pseudo"` (variance pondérée de η), aux moyennes
et écarts types des réajustements lm, glm et mixtes (lmer, glmer,
glmmTMB ; lme n'a pas de poids a priori), et aux facteurs d'échelle des
ajustements bayésiens. Une ligne de poids nul ne compte nulle part.

Options pesées. n − 1 normalisé partout (plus simple, une branche de
moins) : le binomial groupé s'écarte de l'analyse individuelle de
√((W − 1) n / (W (n − 1))), 5,4 % pour 10 groupes de 100 essais.
Σw − 1 partout : exact pour des poids entiers de toute famille, mais NA
quand Σw ≤ 1 et dépendant de l'échelle des poids. La formule de
`datawizard::weighted_sd()` (donc `effectsize` et
`parameters::standardize_info()`), 1 − Σw̃² au dénominateur, est
invariante d'échelle mais ne correspond à aucune des deux lectures ; pour
un lm l'écart disparaît dans sd(x)/sd(y), il reste pour les méthodes X
seul des glm (β(lwt) −0,474997 chez effectsize contre −0,474151 aux
données répétées). Il n'est fixé dans aucun test.

Qui porte des essais. Les poids d'un ajustement bayésien pondèrent la
vraisemblance : brms prend les essais dans `trials()`, rstanarm dans la
réponse `cbind()`. `stanreg` et `brmsfit` suivent donc toujours la règle
générale (relecture du 19.12, vérifié par exécution sur un `stan_glm`
`cbind()` et un `brm` `trials() + weights()` à poids entiers). Pour
glmmTMB, les poids d'une réponse `cbind()` sont le produit des essais et
de l'argument `weights` (`.glmmTMB_binomial_trials()`) : glmmTMB
multiplie la log-vraisemblance par ces poids, et un ajustement `cbind()`
de poids k est celui de ses lignes répétées k fois (log-vraisemblance et
β égaux, mesuré).

Taille : deux fonctions de 10 lignes dans `weighted_stats.R`, trois de
quelques lignes dans `standardize_lm.R`, une dizaine d'appels changés.

### 2. RMSE pondéré

sqrt(Σ w e² / Σ w), sans correction de ddl, pour lm, glm, glm.nb et
brglmFit (les classes qui offrent le RMSE), dès que leurs poids a priori
ne valent pas tous 1. Classes qui passent par ce calcul
(`extract_fit_stats()`, atteint par `as_regression_frame.lm()` seul),
vérifiées par exécution le 19.12 : lm, glm, negbin (glm.nb), brglmFit et
les objets `lm.beta`, où `stats::weights()` rend les poids a priori. rlm,
svyglm, geeglm, rms::Glm, ols et lmrob ont leur propre méthode et
n'atteignent pas ce bloc. Mesuré d'abord : la formule seule ne rend pas le
RMSE d'un binomial groupé sur ses lignes individuelles. Une ligne de s
succès sur w essais à la probabilité p apporte, au niveau de l'essai,
s(1 − p)² + (w − s)p² = w[(y − p)² + y(1 − y)] ; le terme y(1 − y) est
ajouté pour les familles binomiale et quasi-binomiale quand les poids
sont des essais (`.reg_trials_weights()`) et que les succès y·w sont
entiers à 1e-6 près. Une proportion continue (logit fractionnaire) garde
sqrt(Σ w e² / Σ w). La réponse est la valeur ajustée plus le résidu :
`fit$y` est NULL sous `glm(y = FALSE)`, qui rendait un RMSE nul. Le
groupé `cbind()`, la proportion avec ses essais et les lignes 0/1 donnent
0,4467943 tous trois.

La « Root MSE » de Stata ([R] regress, Methods and formulas, Weighted
regression, rregress.pdf p. 23, lue) est sqrt(Σ w* e² / (N − k)), poids
normalisés : un σ̂, la ligne `sigma` de spicy et non le RMSE.
`performance::rmse()` ne pondère pas.

### 3. `ame_type = "sd"`

`.ame_gap_size()` prend l'écart type pondéré de `.reg_wmoments()` dès que
les poids de l'AME ne valent pas tous 1, avec la règle des essais quand
l'ajustement en porte (argument `trials`, posé par `.spicy_avg_ame()` et
`build_ame_contrasts_for_predictor()` ; pour l'AME marginale d'un mixte,
la famille se lit sur l'ajustement sorti de son enveloppe). Un glm, un
glmer ou un glmmTMB groupé rend l'AME `"sd"` de ses lignes 0/1, sous les
trois `ame_re`. Les deux moteurs restent
d'accord : marginaleffects reçoit l'écart numérique par une fonction
(`.ame_gap()`), jamais le raccourci `"sd"`. Stata `margins` calcule ses
statistiques avec les poids de l'estimation ([R] margins, option
`noweights`, rmargins.pdf p. 8, lu). Le raccourci `"sd"` de
marginaleffects 1.0.0 ne pondère pas (source lue).

`.ordinal_offset_ame()` garde la règle générale : polr et lrm n'ont pas
de famille binomiale.

### 4. Offset écrit dans la formule (point 13b)

`.refit_offset_by_value()` lit chaque terme `offset()` de la formule dans
sa colonne du cadre, l'ajoute à l'offset de l'argument et le retire de la
formule du réajustement. Seules les colonnes des termes de la formule
sont lues : glmmTMB range aussi son argument `offset =` sous une colonne
`offset(...)`, à côté de `(offset)` (une première version le comptait
deux fois ; le test existant l'a vu). La ligne d'avertissement qui
renvoyait à l'argument `offset` est retirée. lm et glm ne retombent plus
sur `"posthoc"`, les mixtes ont leurs β. `effectsize` n'est pas un
étalon : il standardise l'offset lui-même (`offset(log(Holders))` donne
des NaN et β(x1) 0,355 contre 0,204).

### 5. Ordonnée du réajustement (point 13a)

Gardée (convention d'`effectsize`). Vérifiée par exécution : lm à
prédicteurs numériques (0), avec un facteur (0,20080226), avec un offset
(0,20111229), glm binomial avec offset sur l'échelle du lien
(−1,63424044) ; chaque fois égale à la prédiction aux moyennes des
prédicteurs numériques, au niveau de référence des facteurs et à un
offset nul. Phrase ajoutée à l'aide de `standardized`.

### 6. Covariables des termes aléatoires (point 13c)

`.random_scaled_copies()` : dans les termes aléatoires (côté gauche de
chaque `|` et `||` pour lmer, glmer, glmmTMB ; l'argument `random` d'un
lme, formule, pdMat ou liste), une covariable lit une copie divisée par
son écart type, sans centrage. La partie fixe reste z-scorée. Le modèle
réajusté est le modèle d'origine : log-vraisemblance égale au jacobien de
l'échelle près (écart ≤ 2e-7). Avant (0.14.1), sur sleepstudy
déséquilibré : `(0 + Days | Subject)` 0,5983356 contre 0,5608888,
`(Days || Subject)` 0,5617599 contre 0,5604995,
`(0 + I(Days^2) | Subject)` 0,5674727 contre 0,5361629 ; glmer
`(0 + t | subject)` sur epil −0,0636013 contre −0,4102622. Une structure
à ordonnée corrélée ne change pas (au bruit de l'optimiseur près).

## Étalons

- `test-standardize_weighted.R` : lm contre `lm.beta` à 1e-10 (toutes
  méthodes) ; à la main b × SD_w(x) / SD_w(y), 0,1631842642 pour lwt ;
  poids × 10 inchangés ; glm binomial à poids entiers égal aux lignes
  répétées (1e-6, toutes méthodes et pseudo) ; essais à la main ; Poisson
  et binomial non entier sur la règle générale ; `cbind()` groupé et
  proportions égaux aux lignes 0/1 (β à 1e-6, RMSE à la main par les
  essais) ; RMSE à la main, invariant d'échelle, égal aux lignes répétées ;
  poids nuls Z = D ; réajustement glmmTMB pondéré à la main ; AME `"sd"`
  pondérée égale à b × SD_w (lm) et à `avg_comparisons()` appelé seul avec
  le même écart (glm) ; AME `"sd"` groupée égale à celle des lignes 0/1
  (glm, glmer et glmmTMB sous les trois `ame_re`), erreur type comparée à
  `avg_comparisons()` appelé sur le même objet ; RMSE de `glm(y = FALSE)`
  et d'une proportion continue ; glmmTMB `cbind()` pondéré contre lignes
  répétées ; poids bayésiens jamais des essais.
- `test-rows_zero_weights_std.R` (sections Stan, hors CI) : `stan_glm`
  `cbind()` et `brm` `trials() + weights()`, poids entiers, règle générale.
- `test-standardize_random_slopes.R` : lmer `(0 + x | g)`, `(x || g)`,
  `I(x^2)` ; glmer `(0 + t | g)` ; glmmTMB `diag()` et `(0 + x | g)` ; lme
  `pdDiag` et `~ 0 + age | Subject`. Log-vraisemblance du réajustement à
  la main égale à celle du modèle d'origine au jacobien près (1e-6), β de
  spicy égal au réajustement à la main (1e-6) et à `"posthoc"` (deux
  passages d'optimiseur : écarts mesurés sous Windows de 1e-10 à 7,2e-6,
  tolérances de 1e-5 à 1e-3, cent fois l'écart au moins).
- `test-standardize_offset.R` : offset de formule dans lm, glm, glm.nb,
  glmer, lmer, glmmTMB, contre des réajustements à la main ; argument et
  formule additionnés ; argument glmmTMB compté une fois.
- Sans poids : 66 tableaux (13 ajustements, tous jetons, RMSE et AME
  `"sd"`, poids tous à 1, poids 0 et 1) identiques au bit près entre la
  base et le lot.

## Ajout du 19.12 : les essais d'un ajustement bayésien

Mesuré à l'intégration sur un binomial groupé (`cbind(s, f) ~ x`). Le
rapport β / b vaut 0,7358 pour le `glm()`, qui prend l'écart type d'une
ligne par essai (décision 1), et 0,7745 pour le même modèle ajusté par
`rstanarm::stan_glm()`, qui garde l'écart type de ses lignes groupées.
Avant ce lot, les deux moteurs donnaient la valeur des lignes groupées.

La règle des essais ne s'applique pas à un ajustement bayésien :
`.reg_trials_weights()` rend `FALSE` pour `stanreg` et `brmsfit`, dont
les poids pondèrent la vraisemblance. Les essais de `trials()` (brms)
et de la réponse à deux colonnes (rstanarm) ne sont pas des poids et
rien ne les compte. L'aide de `standardized` le dit.

Suite proposée à Amal : compter ces essais dans les écarts types, dans
l'AME `"sd"` et dans le RMSE, avec des tests Stan locaux.
