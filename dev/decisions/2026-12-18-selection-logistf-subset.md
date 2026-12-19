# ADR 2026-12-18 — selection à poids nuls, `subset` ignoré par logistf et les fits en deux étapes

**Statut** : décidé sous délégation le 18 décembre 2026 (point 14 de
`dev/_source/2026-12-18/decisions_amal_1218.md`, approuvé par Amal ;
poids nuls de selection, décidé sous délégation), mesuré et codé le
même jour (lot `sel`), à relire par Amal.

Versions mesurées : sampleSelection 1.2.16, logistf 1.26.1, R 4.6.2
sous Windows. Données : `MASS::birthwt` (189 lignes). Pour les poids,
celles de `test-rows_zero_weights_engine.R` : poids 1 à 3, 12 lignes de
poids nul, 177 observations. Pour `subset` : `age > 18` garde 154
lignes et en écarte 35. Scripts et sorties dans le scratchpad du lot
(`a1_probe.R` à `c2_before.R`).

## 1. selection par maximum de vraisemblance à poids nuls : le tableau est rendu

Le lot moteur refusait tout `selection()` à poids nuls
(`2026-12-18-lignes-poids-nuls-moteur.md`, section 7). Par maximum de
vraisemblance, les estimations sont pourtant celles du modèle sans ces
lignes (écart 3e-13 avec `reltol = 1e-14`, logLik égaux). Seuls les
comptes prennent ces lignes. Mesuré : `param$nObs` 189 contre 177,
`param$N1` 74 contre 70, `param$df` 178 contre 166, BIC 2660,34 contre
2659,62.

Décision : le cadre prend ces quatre nombres sur les lignes de poids
positif. n vaut `nobs()` moins les lignes de poids nul, les ddl des
tests t `param$df` moins ces lignes, et les p sont recalculés sur ces
ddl à partir du t de `summary()`, comme le fait `coefTable()`. Le BIC
passe par `.bic_on_n()` et la phrase « Outcome observed for 70 of 177 »
prend N1 sur les mêmes lignes. Rien ne change sans ligne de poids nul.

Les comptes se lisent d'abord dans les données (reprise du
coordinateur, 01 h 06). `.selection_fit_rows()` réévalue `data` dans
l'environnement des termes, refait les deux cadres de modèle et la
règle d'exclusion de `selection()` (réponse ou régresseurs de sélection
manquants, résultat ou régresseurs de résultat manquants sur une ligne
sélectionnée, poids manquant), puis vérifie qu'elle retrouve `nObs` et
`N1`. n0 compte alors les poids nuls de ces lignes et n1 les lignes
sélectionnées de poids positif. Sur l'exemple, 4 des 12 lignes de poids
nul sont sélectionnées et 8 ne le sont pas : N1 74 − 4 = 70.

Les poids viennent de l'ajustement et l'indicateur de sélection des
données d'aujourd'hui : des données triées après l'ajustement gardent
nObs et N1 et les apparieraient mal (mesuré : n1 67 pour 70). Avant de
rendre les comptes, la voie données vérifie donc l'alignement ligne à
ligne sur les zéros de construction du gradient : autant de lignes que le
gradient, gradient nul sur toute ligne de poids nul, colonnes du résultat
nulles sur toute ligne non sélectionnée. Ce sont des implications à sens
unique, qui tiennent même sous débordement ; vérifiées sur cinq
ajustements légitimes (continu avec poids nuls, avec NA, poids positifs,
binaire à poids positifs constants et variés), aucune violation. Si
l'une échoue, le gradient prend le relais avec ses invariants.

Le gradient par observation (`gradientObs`) ne sert qu'en repli. Y
arrivent les ajustements dont les données sont hors d'atteinte ou ont
changé, ceux qui portent un `subset` dans leur appel et ceux dont les
termes ont été retirés de l'objet. Ce gradient vaut le poids fois le
score : 0 sur une ligne de poids nul, non nul ailleurs, le terme probit
dépendant des coefficients de sélection. Parmi les lignes de poids
positif, le résultat est observé là où le gradient dans les
coefficients de résultat n'est pas nul. Deux invariants sont vérifiés
à chaque tableau : n0 ne dépasse pas le nombre de poids nuls que l'objet
garde, et N1 − n1 ne dépasse pas n0. S'ils ne tiennent pas (une densité
sous-dépassée, par exemple), le tableau est refusé avec le remède
« retirer les lignes de poids 0 et réajuster », jamais rendu avec un
compte faux. Les deux refus sont testés sur un objet modifié.

Exécuté (`e1_binary.R`) : avec deux lignes de poids nul et une valeur
manquante, les deux voies donnent n0 = 4 et n1 = 72, les comptes de
l'ajustement sans ces lignes (nObs 183, N1 72). Le test
« ligne nulle avec NA » fixe le cas où compter les zéros du vecteur des
poids donnerait 13 pour 12 lignes nulles dans l'ajustement : la voie
données ne compte que les lignes que l'ajustement a gardées.

Avant et après, rejoués (`c2_before.R`) :

| | 0.14.1 | base `763ce4c8` | lot |
|---|---|---|---|
| n | 189 | refus | 177 |
| ddl des tests | z (Inf) | refus | 166 |
| BIC | 2660,34 | refus | 2659,62 |
| Résultat observé | absent | refus | 70 sur 177 |

L'estimation en deux étapes reste refusée : ses estimations comptent
ces lignes (écart 0,006). Son titre devient « A two-step `selection`
fit with zero weights is not supported. ». Une sentinelle mesure chacun
des deux comportements du moteur.

La réponse binaire par maximum de vraisemblance n'est pas atteignable
avec des poids nuls : sampleSelection s'arrête sur « NA in the initial
gradient », avec ou sans `start =` et en BFGS (exécuté). Sans poids nul,
pondérée, elle se tabule (testé, n 189). Une sentinelle se saute le jour
où le moteur l'ajuste, pour qu'on teste alors ses comptes.

## 2. `weights_kind` d'un selection pondéré

Confirmé : un `selection()` pondéré sortait avec `weights_kind = "none"`.
Le champ ne change rien de visible pour cette classe (la note « Weights:
w. » lit l'appel, et seul le libellé WLS d'un lm lit le champ). Il suit
maintenant la règle de `.weights_kind_from_fit()` : des poids qui
varient donnent `"case"`, des poids constants `"none"`. Les poids sont
ceux du fit en deux étapes, ou ceux du départ en deux étapes d'un fit
par maximum de vraisemblance. Un fit parti d'ailleurs n'en garde pas :
son appel le dit pondéré, il est rangé `"case"`.

## 3. Vu en passant : treatReg ignore ses poids, refusé

`selection()` abandonne les poids de tout modèle autre que le tobit-2,
avec un avertissement à l'ajustement (« argument 'weights' is ignored
in type-treatment models », lu dans le code et exécuté). Un `treatReg()`
pondéré est l'ajustement sans poids (coefficients identiques au bit),
et la note le disait pondéré. La 0.14.1 le tabulait aussi, sans la
phrase des poids. Refus `spicy_unsupported`, remède « Refit the model
without `weights`. », essayé. Sentinelle : le jour où les coefficients
diffèrent, le test se saute et dit de lever le refus.

## 4. Un fit en deux étapes privé de `$lm`

Rejoué : `summary()` de sampleSelection s'arrête alors sur son propre
message (« $ operator is invalid for atomic vectors »), avant spicy.
`heckit2fit()` pose toujours `$lm` (lu) : le cas n'existe que pour un
objet retouché après l'ajustement. Refus `spicy_unsupported` qui dit la
cause, avec le remède essayé (l'objet tel que `heckit()` le rend). Un
fit avec `inst` garde un objet systemfit dans `$lm`, que `summary()`
lit (lu, non exécuté).

## 5. Point 14 : un `subset` que l'ajustement a ignoré

### Ce que font les moteurs

Exécuté (`b2_engines.R`) et lu dans le code :

| Appel | `subset` |
|---|---|
| `logistf()`, toute option (`firth`, `pl`, `flic = TRUE`) | ignoré : il tombe dans `...`, absent du `model.frame()` |
| `flic()`, `flac()` à formule, `subset` vecteur | ignoré |
| `flic()`, `flac()` à formule, `subset = age > 18` | erreur d'amont (`list(...)` l'évalue hors des données) |
| `flic(fit)`, `flac(fit)` d'un logistf | l'appel du premier fit est perdu |
| `selection(method = "2step")`, `heckit()` | ignoré : `heckit2fit()` ne le reçoit pas |
| `selection()` par maximum de vraisemblance | appliqué (n 154, écart 2,6e-7) |
| `selection()` par maximum de vraisemblance, pondéré | erreur d'amont (longueur des poids) |
| `heckit(method = "ml")`, `treatReg()` | erreur d'amont (« ..1 utilisé dans un mauvais contexte ») |

### Détection

Une seule fonction, `.warn_ignored_subset()`, appelée par les deux
classes. L'appel porte `subset`. Les données et le `subset` sont
réévalués là où l'ajustement les a évalués : l'environnement de sa
formule. Le `subset` est lu comme `model.frame()` le lit (vecteur
logique, une valeur manquante écarte sa ligne, ou indices de lignes).
L'avertissement sort quand des lignes que ce `subset` écarte figurent
parmi les lignes de l'ajustement, reconnues à leurs noms de ligne : le
cadre du modèle d'un logistf, la matrice du probit d'un fit en deux
étapes. Sans cadre de modèle (`model = FALSE`), le n de l'ajustement
suffit quand il dépasse les lignes gardées (« at least »).

Relecture du coordinateur, le même soir : la fonction a ignoré
`subset` dans tous les cas, et le tableau montre un ajustement sur
toutes les lignes. Le seul cas sans avertissement est celui où le
`subset` réévalué n'écarte prouvablement aucune ligne de l'ajustement :
il garde toutes les lignes, ou n'écarte que des lignes qu'une valeur
manquante écarte déjà (reconnues aux noms de ligne). Un fit par maximum
de vraisemblance, qui applique le `subset`, n'entre pas dans la
fonction (mesuré, et tenu par le test).

Quand les données ou le `subset` ne se réévaluent plus (données locales
d'une fonction, formule écrite ailleurs, données qui ne sont pas un
tableau, indices des deux signes) ou que les lignes de l'ajustement ne
sont plus des lignes des données (données modifiées depuis),
l'avertissement sort quand même. Son texte reste vrai sans les données
et ne donne pas de compte :

    x Its fitting function ignores `subset`: the fit was made on the rows
      of its data without regard to `subset = age > 18` (n = 189).
    i Filter the data before fitting, without `subset`.

`flic(fit)` et `flac(fit)` : le logistf d'origine a ignoré son `subset`
lui aussi, mais l'objet n'en garde rien. Mesuré (`d1_flic_obj.R`) : ses
éléments sont `coefficients`, `alpha`, `terms`, `var`, `df`, `loglik`,
`n`, `formula`, `call`, `linear.predictors`, `predict`, `prob`,
`method`, `method.ci`, `ci.lower`, `ci.upper`, `control`, `modcontrol`,
`model` (plus `augmented.data` pour flac). Leur `call` est
`flic.logistf(lfobject = lf)`, aucun élément n'est un appel qui porte
`subset`, et l'environnement de la formule est celui de l'appel du
logistf, pas l'objet. Lire l'appel d'origine voudrait évaluer le symbole
`lf`, qui a pu changer depuis. Limite admise : pas d'avertissement.

Limite admise : une variable de l'appel modifiée depuis l'ajustement
sans changer les noms de ligne est lue dans son état présent, comme le
fait déjà `.logistf_ame_rows()`.

Les deux fonctions (`.subset_rows()`, `.warn_ignored_subset()`) sont
dans `R/regression_extract.R`, à côté des assistants des poids nuls. La
classe est inscrite dans la taxonomie de `R/abort.R` et de
`R/spicy-package.R`.

### Message

Classe `c("spicy_ignored_subset", "spicy_caveat", "spicy_warning")`,
au modèle de `spicy_nonconvergence` : le tableau rend ce que l'objet
contient. Une fois par modèle (le cadre est construit une fois par
modèle). Remède essayé : le modèle ajusté sur les données filtrées se
tabule sans avertissement, n 154.

    This `logistf` fit did not apply its `subset`.
    x Its fitting function ignores `subset`: the fit uses 35 row(s)
      that `subset = age > 18` drops (n = 189).
    i Filter the data before fitting, without `subset`:
      `data = subset(d, age > 18)`.

Pour des indices, le remède écrit `d[which(keep), ]`.

### Balayage des autres classes

Exécuté (`b1_sweep.R`, `b2_engines.R`) : ajustement avec `subset`
contre ajustement sur les lignes filtrées, n du cadre et coefficients.
Appliqué partout ailleurs : lm, glm, glm.nb, polr, rlm, betareg, clm,
clmm, multinom, lmer, glmer, glmmTMB, lme, gls, gam, zeroinfl, hurdle,
coxph, survreg, flexsurvreg (écart 6e-5, l'optimiseur, n égal), tobit,
ivreg, rq, lm_robust, iv_robust, feols, geeglm, lmrob, glmrob, ols,
lrm, Glm, cph, nls, glm de brglm2, mlogit, plm (vecteur logique). plm
avec une expression et mmrm (pas d'argument `subset`) s'arrêtent sur
une erreur d'amont, jamais en silence. Non mesurés : stanreg et brmsfit
(ajustements Stan), svyglm, svyolr, svycoxph (le `subset` se fait sur
le plan). L'avertissement ne vaut que pour logistf, flic, flac et
selection en deux étapes.

## Étalons

`tests/testthat/test-rows_zero_weights_engine.R` (section selection) :

- tableau métamorphique (cadre et tableau long) du fit à poids nuls
  contre le fit sans ces lignes, `reltol = 1e-14`, coefficients à 1e-6
  et inférence à 1e-3 ; valeurs calculées à part : n 177, ddl 166
  (`param$df` du fit sans ces lignes), N1 70, BIC = −2 logLik + 11
  log(177) et `stats::BIC()` du fit sans ces lignes, p d'une ligne
  recalculé à la main sur 166 ddl ; la note ;
- fit parti d'ailleurs (`start =`) et ligne de poids nul avec une valeur
  manquante (n 176 des deux côtés) ;
- refus en deux étapes, remède essayé ; sentinelles du maximum de
  vraisemblance (nObs, 12 lignes nulles dans le gradient) et des deux
  étapes (écart > 1e-3) ;
- `weights_kind` ; refus de treatReg pondéré et sa sentinelle ; refus
  du fit privé de `$lm`.

`tests/testthat/test-rows_zero_weights_counts.R` : selection par maximum
de vraisemblance passe dans le cas `"equal"` (tolérance 1e-3, celle de
l'inférence, sous `reltol = 1e-14`), selection en deux étapes reste un cas `"spicy"`.

`tests/testthat/test-ignored_subset.R` : avertissement et remède pour
logistf (expression et indices), flic et flac, heckit et selection en
deux étapes ; une fois par modèle ; avertissement sans compte pour des
données hors d'atteinte, modifiées ou illisibles (logistf et heckit) ;
aucun avertissement pour un `subset` sans effet sur les lignes de
l'ajustement, un fit par maximum de vraisemblance, `flic(fit)`. Sentinelle par moteur : le
jour où il applique `subset`, le test se saute avec la marche à suivre.

## Signalements amont à faire (rien de posté)

Reproductions les plus courtes, avec `d <- MASS::birthwt`,
`fs <- I(smoke == 1) ~ age + lwt + race` et `fo <- bwt ~ age + lwt + ht`.

1. sampleSelection, `subset` ignoré en deux étapes :
   `heckit(fs, fo, data = d, subset = age > 18)$param$nObs` vaut 189
   (154 attendu). `selection()` ne transmet pas `subset` à
   `heckit2fit()`.
2. sampleSelection, `heckit(fs, fo, data = d, method = "ml", subset =
   age > 18)` et `treatReg(smoke == 1 ~ age + lwt, bwt ~ age + smoke,
   data = d, subset = age > 18)` s'arrêtent sur « ..1 used in an
   incorrect context, no ... to look in ».
3. sampleSelection, par maximum de vraisemblance, des poids et un
   `subset` ne vont pas ensemble : `selection(fs, fo, data = d, subset =
   age > 18, weights = rep(1, 189))` donne « number of weights (189) is
   not equal to the number of observations (154) », et avec 154 poids
   « … (154) … (189) », le départ en deux étapes ignorant `subset`.
4. sampleSelection, réponse binaire par maximum de vraisemblance avec un
   poids nul : `w <- rep(1, 189); w[4] <- 0; selection(fs, I(bwt <
   2500) ~ age + lwt, data = d, weights = w)` s'arrête sur « NA in the
   initial gradient ».
5. sampleSelection, `treatReg()` abandonne ses poids (avertissement
   seulement) : les coefficients de `treatReg(..., weights = w)` et de
   `treatReg(...)` sont égaux au bit.
6. logistf 1.26.1, `subset` ignoré : `logistf(low ~ age, d, subset =
   age > 18)$n` vaut 189. Il tombe dans `...`, absent du
   `model.frame()`. Même chose pour `flic()` et `flac()`, où
   `subset = age > 18` s'arrête même sur « object 'age' not found »
   (`list(...)` l'évalue hors des données).
7. logistf, `flic()` et `flac()` à formule n'atteignent pas des données
   locales à une fonction : `f <- function() { dl <- d; flic(low ~ age,
   data = dl) }; f()` donne « object 'dl' not found » (le logistf est
   évalué dans le cadre de `flic.default()`).
