# ADR 2026-12-17 — Poids nuls : coefficients standardisés

**Statut** : décidé sous délégation le 17 décembre 2026 (lot `stdzw`), à
relire par Amal.

## Contexte

Une ligne de poids a priori nul reste dans le cadre du modèle sans être
une observation (fiche `2026-12-17-lignes-poids-nuls-effectifs.md`). Les
écarts types de la standardisation étaient pris sur toutes les lignes du
cadre, nulles comprises : `apply(mm, 2, stats::sd)` et
`stats::sd(y)` dans `scale_and_rebuild()`, `scale()` sur tout le cadre
dans les deux réajustements (lm, glm) et dans celui des modèles mixtes,
`var(eta)` sur toutes les lignes pour l'écart type de Y* de Menard.
Aucun message.

Mesure (exécutée), `lm(bwt ~ age * smoke + lwt, weights = w)` sur
`MASS::birthwt`, 8 poids nuls, 181 observations, `"posthoc"` :
β(age) 0,087142675 et β(lwt) 0,191296634 au lieu de 0,084171936 et
0,194899393, valeurs du même modèle ajusté sans ces lignes et de
b × sd(x) / sd(y) calculé à la main sur les 181 lignes. Écart relatif
maximal des colonnes β entre les deux tableaux, avant correction : 0,7 à
3,5 % selon la classe et la méthode. Même défaut dans la 0.14.1 pour lm,
glm, glm.nb et brglmFit (exécuté, mêmes écarts). Dans la 0.14.1, glmer et
glmmTMB pondérés n'avaient pas de lignes β du tout (réajustement refusé) :
le défaut des modèles mixtes n'existe que dans le cycle en cours.

## Décision

Les lignes se lisent dans l'ajustement : `.positive_weight_rows()` sur
les poids a priori (`stats::weights(fit)` pour lm et glm, la colonne
`(weights)` du cadre pour glmer et glmmTMB). Deux outils dans
`R/standardize_lm.R` : `.std_obs_rows(fit)` (NULL sans poids nul) et
`.z_on_rows(x, rows)`, qui applique à toutes les lignes la moyenne et
l'écart type des lignes positives. Sans `rows`, elle rend
`as.numeric(scale(x))` tel quel.

- `"posthoc"`, `"basic"`, `"smart"` (lm et glm) : la matrice du modèle et
  la réponse sont réduites aux lignes positives avant le calcul des
  facteurs d'échelle. La détection des colonnes binaires de `"smart"` se
  fait sur ces mêmes lignes, comme pour l'ajustement sans elles.
- `"refit"` (lm, glm, glm.nb, brglmFit) : z-scores pris sur les lignes
  positives. Les lignes nulles restent dans le réajustement, où elles
  pèsent 0. Elles y restent pour que le vecteur `cluster` et l'estimateur
  de variance voient les mêmes lignes que l'ajustement d'origine.
- `"pseudo"` (glm binomial) : `var(eta)` sur les lignes positives.
- Modèles mixtes : glmer et glmmTMB z-scorent sur les lignes positives.
  lmer n'est pas touché : lme4 compte une ligne de poids nul dans ses
  estimations (fiche précédente, écart relatif des coefficients jusqu'à
  1,56). Le tableau garde le réajustement sur toutes les lignes, cohérent
  avec les lignes B du même ajustement. lme n'a pas de poids a priori
  (`weights` y est une fonction de variance).

La convention ne change pas : les écarts types restent non pondérés,
pour toutes les méthodes, pris désormais sur les lignes de poids
positif. Un ajustement sans poids nul ne change en rien (balayage de 55
tableaux, différence nulle au bit près contre la base `30d749b2`).

Options écartées. Retirer les lignes nulles du cadre avant le
réajustement : même β, mais un `cluster` donné en vecteur ne serait plus
aligné et l'estimateur de variance verrait d'autres lignes que les
lignes B. Écarts types pondérés : change la convention de tous les
ajustements pondérés, décision séparée (voir plus bas).

## Ce que font les autres outils (exécuté, lm additif)

- `lm.beta::lm.beta()` (1.7.3) prend des écarts types pondérés : les lignes nulles
  n'y comptent pas, Z = D (β(lwt) 0,19473).
- `effectsize::standardize_parameters()` (effectsize 1.0.3, datawizard 1.5.0) prend
  aussi des écarts types pondérés par défaut, mais Z ≠ D pour les quatre
  méthodes (β(lwt) 0,19217 contre 0,19473) : même défaut que spicy avant
  ce lot.
- spicy, après correction : non pondéré, Z = D (β(lwt) 0,19579).

## Ajustements bayésiens

`.stan_beta_scale_factors()` (`R/regression_frame_stan.R`) prenait
`model.matrix(fit)` et `sd(y)` sur toutes les lignes. Un `stan_glm()`
pondéré à poids nuls est accepté, et ses facteurs d'échelle différaient
(exécuté : 0,04193 contre 0,04272 pour lwt sur birthwt). La matrice et
la réponse sont maintenant réduites aux lignes de poids positif. Les
poids sont lus dans l'ajustement : `weights()` d'un stanreg, alignés ligne
à ligne sur `model.frame()` et `model.matrix()` (exécuté avec deux
lignes à `NA`, 187 lignes des deux côtés). Pour un brmsfit, ce sont les
poids que brms a passés à Stan, `brms::standata(fit)$weights`, égaux à la
colonne des données et de même longueur que la matrice d'`insight`
(exécuté, 187 lignes). Si la longueur ne correspond pas, l'appel est
refusé plutôt que calculé sur d'autres lignes.

Pas d'étalon Z = D exact : les a priori autoscalés de rstanarm lisent
toutes les lignes, et les tirages portent un bruit de Monte-Carlo.
L'étalon est le facteur d'échelle lui-même, b × sd(x) / sd(y) calculé à
la main sur les lignes de poids positif, et la médiane des tirages ainsi
mis à l'échelle (tests locaux seulement, comme tous les tests Stan).

Vu sans le changer : un brmsfit gaussien pondéré (`y | weights(w) ~ x`)
est refusé pour `standardized`, avec le motif « the numeric response
… could not be recovered ». `insight::find_response()` y rend deux noms
(`bwt` et `w`), et la lecture par nom attend un seul nom. La cause dite
n'est pas la vraie.

## Hors lot, rapporté

Erreurs types jackknife sous poids nuls : les lignes B diffèrent déjà
(lot des grappes), et les lignes β suivent.

## Étalons

`tests/testthat/test-rows_zero_weights_std.R` :

- Z = D, toutes colonnes numériques de la table longue, à 1e-8 : lm
  (interaction, facteur × continu à poids non entiers, offset en
  argument, `subset` et lignes à `NA`), glm binomial logit et probit,
  Poisson avec offset, Gamma, glm.nb, toutes méthodes (pseudo pour les
  binomiaux). brglmFit à 1e-7.
- Modèles mixtes sur données à vraie structure de groupes, Z, D et le
  réajustement à la main convergés sans aucun avertissement ni message
  (vérifié dans le test) : glmer binomial (`MASS::bacteria`) et Poisson
  (`MASS::epil`) à 2e-5, l'écart des deux ajustements de Laplace étant
  de 5e-6. glmmTMB binomial, Poisson et gaussien (`lme4::sleepstudy`,
  pente aléatoire) à 1e-8. Statistiques d'ajustement demandées sans R².
- Valeurs à la main : b × sd(x) / sd(y) sur les 181 lignes
  (0,194899393 pour lwt), réajustement `lm(scale(y) ~ scale(x))` sur les
  181 lignes, Menard b × sd(x) / √(var(η) + π²/3) sur les 181 lignes.
- Sans poids nul, `.std_obs_rows()` rend NULL et `.z_on_rows()` rend
  `scale()` à l'identique.

## Décision laissée à Amal

Écart type pondéré ou non pour un ajustement pondéré. Aujourd'hui non
pondéré pour toutes les méthodes (algébriques, réajustements, pseudo).
`lm.beta` et `effectsize` pondèrent. Une bascule changerait les β de tout
ajustement pondéré, pas seulement de ceux à poids nuls.
