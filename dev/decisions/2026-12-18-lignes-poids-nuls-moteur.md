# ADR 2026-12-18 — Poids nuls que le moteur compte : refus avec la cause

**Statut** : décidé sous délégation le 17 décembre 2026 (critère : jamais
silencieusement faux), mesuré et codé le 18 décembre (lot `moteur`),
relu et étendu le même jour (sections 2, 4 et 6, « Relecture du 18.12 »),
à relire par Amal.

## Contexte

Une ligne de poids a priori nul n'est pas une observation. Les lots du
17.12 ont rendu le tableau d'un ajustement à poids nuls (Z) égal à celui
du même modèle réajusté sans ces lignes (D) pour toutes les classes dont
le moteur rend les mêmes estimations des deux côtés
(`dev/decisions/2026-12-17-lignes-poids-nuls-effectifs.md`). Le balayage
de `tests/testthat/test-rows_zero_weights_counts.R` rangeait six classes
dans un cas `"engine"` : le moteur compte ces lignes, et le tableau
sortait sans un mot, avec des nombres qui ne sont pas ceux de D.

Données des mesures, sauf mention : `MASS::birthwt` (189 lignes), poids
1 à 3, 8 lignes de poids nul plus les 4 lignes de la grappe 40, soit 12
lignes nulles et 177 observations. « Épars » désigne les 8 lignes
seules (181 observations, aucun niveau de groupe vidé). Écart = plus
grand écart relatif des coefficients (effets fixes d'un modèle mixte).
Scripts et sorties : `dev/_source/2026-12-18/sondes/moteur/`
(`m1_engine.R` à `m13_rlm.R`).

## Décision

Ces ajustements sont refusés à l'entrée du cadre (`as_regression_frame()`,
donc `table_regression()`), classe `spicy_unsupported`. Le message dit
le nombre de lignes de poids nul, la cause et le remède :

    A `glmerMod` fit with zero weights is not supported.
    x 12 row(s) have a prior weight of 0, and the fit counts them: the
      Gamma family keeps the random effects of 1 level(s) of `id` whose
      rows all weigh 0, and its estimates are not those of the model
      without these rows.
    i Drop the rows of weight 0 from the data and refit the model.

Le remède ne promet pas les mêmes estimations : le moteur compte ces
lignes, le modèle réajusté est autre. Il a été essayé pour chaque classe
(l'ajustement sur les lignes de poids positif se tabule).

Un seul assistant dans `R/regression_extract.R`, à côté de
`.positive_weight_rows()` : `.refuse_zero_weights(n0, title, cause,
remedy, unit)`, avec `.zw_engine_cause(why)` qui écrit la cause commune
(« the fit counts them: <why>, and its estimates are not those of the
model without these rows ») et `.zw_count()`. Les trois refus existants
(`.refuse_rq_zero_weights()`, `.refuse_rms_zero_weights()`,
`.refuse_mlogit_zero_weights()`) peuvent l'appeler sans changer leur
texte. Leurs fichiers ne sont pas dans ce lot (deux sont dans ceux des
lots grappes et AME du même jour) et la conversion est laissée à
l'intégration.

Pas de nom de package dans les messages : la classe suffit.

## Les classes

### 1. lmer : refus dès qu'un poids est nul

lme4 2.1.0 ne traite pas un poids nul comme une ligne absente. Le
critère (`devCrit()`, lu) retranche `sum(log(weights(object)))` : la
log-vraisemblance vaut −Inf. La variance résiduelle est profilée sur les
`n` lignes du cadre. Mesuré : écart 0,353 (0,155 en épars), n 189 contre
177, écart type de l'effet aléatoire 285,2 contre 0 (D singulier).
`sleepstudy` à 4 poids nuls : écart type de l'intercept 28,74 contre
26,63, logLik −Inf contre −856,72, en REML comme en ML.

Le seul message était `spicy_nonconvergence` (« gradient non nul »),
dont le remède (changer d'optimiseur) est faux pour cette cause. Le
refus sort avant lui (vérifié : aucun avertissement de spicy avant
l'erreur). Un lmerTest hérite du refus. Un lmer sans poids nul et un
lmer à poids tous positifs se tabulent comme avant.

Cause écrite : « its log-likelihood is infinite ».

### 2. glmer : liste blanche, binomiale négative refusée sous tout poids

Mesuré deux fois : sur la fonction de déviance de lme4 aux mêmes
paramètres (relecture du 17.12) et par l'écart des ajustements complets
(18.12).

| Famille, lien | Épars | Niveau de groupe vidé |
|---|---|---|
| binomiale logit, probit, cloglog | 0 | 0 |
| Poisson log, sqrt | 0 | 0 |
| Gamma log, inverse | 4e-8, 1e-11 | 1,7e-3, 8e-4 |
| inverse gaussienne log | 1e-8 | 3,6e-3 |
| gaussienne log | 0,45, logLik −Inf | 0,52 |
| `negative.binomial(2)` | 0,14 | 0,27 |
| `glmer.nb()` | 0,18 | 0,36 |
| binomiale proportions et essais (`cbpp`, 2 lignes à 0 essai) | 7e-10 | — |

Se tabulent : la binomiale et la Poisson, tout lien, groupe vidé ou non ;
la Gamma et l'inverse gaussienne tant que chaque niveau de chaque facteur
de groupe garde une ligne de poids positif. Tableau entier égal à D à
1e-5 (Gamma et inverse gaussienne en épars, binomiale probit et Poisson
sqrt avec groupe vidé). Refusés, avec leur cause, lue dans
`src/glmFamily.cpp` de lme4 2.1-0 :

- Gaussienne à lien non identité : `GaussianDist::aic()` retranche
  `wt.log().sum()`, −Inf (« its log-likelihood is infinite »).
- Binomiale négative : `negativeBinomialDist::aic()` multiplie par `wt`
  le premier terme seulement. Les termes en `log(mu)`, `lgamma(y + 1)`,
  `lgamma(theta)` ne sont pas pondérés. Le défaut touche tout poids
  différent de 1, et le refus ne dépend donc pas des poids nuls (plus
  bas).
- Gamma ou inverse gaussienne avec un niveau vidé : son effet aléatoire
  reste dans la vraisemblance, déviance 0,03 plus basse (« the Gamma
  family keeps the random effects of 1 level(s) of `id` whose rows all
  weigh 0 »). La cause exacte dans le code de lme4 n'est pas établie.
  Le compte est mesuré.
- Toute autre famille : non mesurée, refusée (« a `<famille>` family has
  not been checked to leave them out »). lme4 n'en ajuste pas d'autre
  aujourd'hui. Le test ajuste une Poisson renommée.

Binomiale négative, sous tout poids. La référence est le même ajustement
sur les lignes répétées selon des poids entiers, qui donne le maximum de
vraisemblance pondéré. Mesuré sur `lme4::grouseticks` avec les poids 1,
3, 2 répétés (`glmernb_pos.R`). Écart = plus grand écart relatif des
effets fixes.

| Ajustement pondéré contre lignes répétées | Écart | logLik |
|---|---|---|
| `glmer.nb()` | 4,97 | 547,56 contre −1733,01 |
| `negative.binomial(2)` | 1,12 | −6157,46 contre −1735,37 |
| Poisson | 5e-8 | égaux |
| glmmTMB `nbinom2` | 2,6e-10 | égaux |

Avec `glmer.nb()`, theta vaut 0,144 contre 2,477 et l'écart type de
l'intercept aléatoire 0 contre 1,04. La première version du lot ne
refusait que les poids nuls. Tranché à la relecture, sous délégation :
tout glmer binomiale négative dont un poids diffère de 1 est refusé,
avant le contrôle des poids nuls.

    A weighted negative binomial `glmerMod` fit is not supported.
    x Its log-likelihood weights only one of its terms: the fit is not
      that of the weighted model.
    i Fit the model with `glmmTMB()` (`family = nbinom2`), which weights
      its likelihood.

Le remède a été essayé (le glmmTMB se tabule). Sans poids, l'ajustement
se tabule comme avant. Le défaut est à signaler en amont. La sentinelle
du test (theta fixé à 2, effets fixes à 0,307 de ceux des lignes
répétées) dira quand lever le refus.

### 3. gam et bam : refus dès qu'un poids est nul

mgcv 1.9.5. La base d'un terme lisse et sa contrainte de somme nulle
sont construites sur toutes les lignes des données (`smoothCon()`,
`colMeans(sm$X)`, lu). Les ddl résiduels sont n moins les ddl effectifs
sur toutes les lignes. La log-vraisemblance gaussienne retranche
`sum(log(w))`. Mesuré :

| Configuration | Écart | AIC Z / D | ddl résiduels Z / D |
|---|---|---|---|
| gam s(age), GCV | 0,087 | Inf / 2856,41 | 185,2 / 173,2 |
| gam s(age), REML | 0,088 | Inf / 2857,48 | 185,1 / 173,1 |
| gam s(age), `sp = 2` fixé | 0,077 | Inf / 2856,89 | 184,3 / 172,3 |
| gam s(age) binomial, REML | 0,100 | 422,17 / 422,17 | 184,5 / 172,5 |
| bam s(age) | 0,388 | Inf / 2857,48 | 185,0 / 173,1 |
| bam s(age), `sp = 2` | 0,045 | Inf / 2856,89 | — |
| gam sans terme lisse, gaussien | 0 | Inf / 2857,28 | 186 / 174 |
| gam sans terme lisse, binomial | 0 | égaux | 186 / 174 |

Aucune configuration ne donne le tableau de D (balayage complet du cadre
et du tableau long) : sans terme lisse, le R² ajusté binomial ou de
Poisson diffère (0,0515 contre 0,0505), les erreurs types Gamma aussi
(0,1086 contre 0,1124), les ddl gaussiens aussi (185 contre 173). Un gam
sans terme lisse est un glm. Refus pour tout gam et tout bam. Cause
écrite : « its residual df, its fit statistics and the basis of its
smooth terms take every row ».

Le refus de CR* sous poids nuls (`R/vcov.R`, lot grappes du 17.12)
sort avant, dans la validation : il reste vrai et inchangé.

Exception : la famille `cox.ph()`. Son argument `weights` porte
l'indicateur d'événement, pas un poids a priori. Un 0 y marque une
censure. Ces ajustements ne sont pas refusés (deux tests de
`test-regression_frame_mgcv.R` l'ont montré).

### 4. rlm : la méthode de pondération s'écrit dans l'appel, poids nuls refusés sous `"inv.var"`

MASS 7.3-66, `rlm.default()` (lu) : sous `"inv.var"` (le défaut), x et
y sont multipliés par `sqrt(weights)`. Une ligne de poids nul devient
une ligne de zéros qui reste dans l'ajustement, de résidu 0. L'échelle
(MAD ou proposal 2 sur n − p) est prise sur toutes les lignes. Mesuré :
écart 0,146, échelle 918,1 contre 991,3 (MM : 0,556). Sous `"case"`, les
poids multiplient les poids IWLS, ces lignes n'en ont aucun : tableau
égal à D (cas `"equal"` du balayage, inchangé).

rlm ne garde `wt.method` que dans son appel, et `summary.rlm()` (lu) le
lit par `object$call$wt.method == "case"`, en littéral. Un `"case"` passé
par une variable ou abrégé (`"c"`) donne les bonnes estimations mais les
erreurs types de `"inv.var"`. spicy lit les erreurs types de
`summary.rlm()`. Mesuré sous poids tous positifs : 0,34 % d'écart sur
`MASS::Boston` (poids 1 à 3) et 0,75 % sur birthwt, alors que la méthode
écrite dans l'appel rend les erreurs types des mêmes lignes répétées (à
1e-8). Avec des lignes de poids nul : 230,54 contre 234,78 sur l'âge.

La première version du lot ne refusait ce cas que sous poids nuls, reconnu
aux poids IWLS des lignes nulles, et laissait les poids positifs à Amal.
Tranché à la relecture, sous délégation. Ce que la variable valait à
l'ajustement ne se relit pas après coup (dans une boucle, elle garde sa
dernière valeur) : aucune évaluation n'est sûre. Règle retenue
(`.rlm_refuse_weights()`) : un rlm pondéré se tabule si son appel écrit
`"case"` ou `"inv.var"` en toutes lettres ou garde le défaut. Sinon
refus :

    A weighted `rlm` fit must write its `wt.method` in the call, in full.
    x `summary.rlm()` reads the method in the call: passed by a variable
      or abbreviated, it is taken for `"inv.var"`, and a fit by case
      weights gets the standard errors of the other method.
    i Write `wt.method = "case"` or `wt.method = "inv.var"` in the call.

Le refus prend aussi un `"inv.var"` passé par une variable, dont les
erreurs types étaient justes : rien ne le distingue de l'autre, et le
remède tient en une ligne. Pesée : la règle remplace la détection par
les poids IWLS (une branche de moins), pour un usage rare des deux côtés.

L'interface à formule de rlm garde des poids de 1 quand aucun n'est
donné. Sous des poids tous égaux à 1, les deux méthodes sont le même
ajustement avec les mêmes erreurs types (écart 0 mesuré, `rlm_unit.R`) :
rien n'est refusé, quelle que soit l'écriture de `wt.method`.

Sous `"inv.var"` écrit ou par défaut, les lignes de poids nul restent
refusées (« under `wt.method = "inv.var"` its scale is taken over every
row »), remède commun. Ce remède ne propose pas `"case"` : c'est un
autre modèle dès que les poids ne sont pas entiers.

Le défaut de `summary.rlm()` est à signaler en amont.

### 5. geeglm : refus hors de l'indépendance

geepack 1.3.13, `update_beta()` dans `src/gee2.cc` (lu) : les lignes
d'une grappe sont multipliées par `sqrt(w)`, puis `H += D' R^-1 D` avec
R la corrélation de travail de toute la grappe. Une ligne de poids nul
reste une ligne de R : les autres lignes de sa grappe prennent le bloc
de l'inverse, pas l'inverse de leur bloc. Sous l'indépendance, R est
l'identité.

Mesuré (binomiale, `low ~ age + smoke + lwt`) : exchangeable 1,59 en
épars et 4,41 avec grappe vidée, ar1 0,018 et 0,016, indépendance
5e-15. `geepack::ohio` (6 lignes nulles) : exchangeable 0,020, ar1 0,035,
avec α égal des deux côtés (la cause est bien l'inversion, pas α).
`dietox` : exchangeable 0,055, ar1 0,175. Le réajustement sans ces lignes
fait planter geepack (erreur de segmentation) pour `"unstructured"`,
`"fixed"` et `"userdefined"` sur ohio et dietox : non comparés. Même
matrice inversée : refusés aussi. Cause écrite : « the `<corstr>`
working correlation of a cluster is inverted over all its rows ».

Un test de perturbation (changer la réponse des lignes de poids nul)
ne voit rien, pour toutes les structures : ces lignes comptent par leur
présence, pas par leur valeur.

### 6. zeroinfl binomiale négative : refus de tout ajustement pondéré

pscl 1.5.9, `gradNegBin()` dans `zeroinfl()` (lu) : la colonne de theta
du gradient est sommée sans les poids (`colSums(cbind(wres_count *
weights * X, wres_zero * weights * Z, wres_theta))`), alors que la
log-vraisemblance les pondère. BFGS s'arrête où ce gradient s'annule,
pas au maximum de la vraisemblance pondérée.

Sous poids nuls, Z contre D : écart 1,0e-3 (départs par défaut), 1,15e-3
(mêmes départs), logLik −411,832014 contre −411,832168.

| Ajustement | Écart Z / D |
|---|---|
| zeroinfl Poisson, géométrique | 0 |
| hurdle Poisson, géométrique | 0 |
| hurdle binomiale négative (comptage, zéro, les deux) | 0 |
| zeroinfl binomiale négative | 1e-3 |

`hurdle` pondère son gradient (`countGradNegBin()`, lu) : tabulé.

Le défaut touche tout poids différent de 1. La référence est le même
ajustement sur les lignes répétées selon des poids entiers, qui donne le
maximum de vraisemblance pondéré. Sur birthwt (177 lignes, 352
développées, peu de surdispersion) : coefficients 3,7e-4, theta 6906
contre 106431, logLik −411,832114 contre −411,831905. Sur
`pscl::bioChemists` (915 lignes, surdispersées, `zinb_pos.R`), avec des
poids 1 à 3 tirés au hasard : coefficients 4,3 %, erreurs types 2,2 %,
theta 2,708 contre 2,663, logLik −3137,107 contre −3137,091. Avec les
poids 1, 3, 2 répétés : coefficients 0,83 %. Un glmmTMB `nbinom2` avec `ziformula` et
les mêmes poids rend le logLik et le theta des lignes répétées. Poisson,
géométrique et hurdle binomiale négative : 1e-8 ou moins.

La première version du lot ne refusait que les poids nuls et laissait le
reste à Amal. Tranché à la relecture, sous délégation : tout zeroinfl
binomiale négative dont un poids diffère de 1 est refusé
(`.zeroinfl_refuse_weighted_negbin()`). Le tableau donnait sans un mot
des estimations qui ne sont pas celles du modèle pondéré.

    A weighted negative binomial `zeroinfl` fit is not supported.
    x The gradient of its theta sums every row without the weights: the
      fit does not stop at the maximum of its weighted likelihood.
    i Fit the model with `glmmTMB()` (`ziformula`, `family = nbinom2`),
      which weights its likelihood.

Le remède a été essayé (le glmmTMB se tabule). Sans poids ou à poids
tous égaux à 1, l'ajustement se tabule comme avant. Le défaut est à
signaler en amont. La sentinelle du test dira quand lever le refus.

### 7. selection : tabulé par maximum de vraisemblance, refusé en deux étapes

sampleSelection 1.2.16. Par maximum de vraisemblance, Z et D ne
diffèrent que de la tolérance de l'optimiseur : écart 4,9e-6 aux
réglages par défaut, 3,0e-13 avec `reltol = 1e-14`, logLik égaux
(−1301,340115). Mais l'ajustement compte ces lignes dans `param$nObs`
(189 contre 177), dans `param$N1` et dans `param$df` : le tableau
prenait n, les ddl des tests t (178 contre 166) et le BIC (2660,34
contre 2659,62) sur ces lignes. Ce lot refusait le cas, la correction
de n, df et BIC étant hors de son périmètre.

Corrigé le même jour par le lot `sel`
(`2026-12-18-selection-logistf-subset.md`, section 1) : par maximum de
vraisemblance, le cadre prend n, N1, les ddl et le BIC sur les lignes de
poids positif, lues dans le gradient par observation (`gradientObs`, 0
sur une ligne de poids nul, gardé aussi par un ajustement parti
d'ailleurs avec `start =`). Le tableau est celui de D (test
métamorphique). En deux étapes, les estimations comptent aussi ces
lignes (écart 0,006) : refus, cause du moteur et remède sans promesse,
titre « A two-step `selection` fit with zero weights is not
supported. ».

### 8. plm : rien à faire

Tout plm pondéré est déjà refusé (« Weighted panel models … are not
supported »), poids nuls ou non (exécuté, `within` et `pooling`). La
0.14.1 ne connaissait pas la classe.

## Relecture du 18.12

Sonde indépendante du lot (`relecture_probe_m.R`, même dossier) : 67
ajustements sur des données réelles autres que celles des tests
(`sleepstudy`, `cbpp`, `grouseticks`, `bacteria`, `mcycle`, `Boston`,
`dietox`, `bioChemists`, `Mroz87`, `lung`), 34 avec des lignes de poids
nul et 33 sans, tabulés sur la base (`481e1167`) puis sur le lot.

- La base tabule les 67. Le lot en refuse 19 : 16 des 34 ajustements à
  poids nuls et les trois ajustements pondérés sans poids nul des
  sections 2, 4 et 6.
- Chacun des 16 refus répond à un écart mesuré sur la base entre le
  tableau de l'ajustement à poids nuls et celui du même ajustement sans
  ces lignes. Le plus petit vaut 3,5e-4 (glmer Gamma dont un lieu entier
  pèse 0). Pour les trois lmer, des erreurs types manquent d'un côté.
- Les 18 ajustements à poids nuls que le lot tabule rendent le tableau
  de la base, égal à celui de l'ajustement sans ces lignes. Plus grand
  écart relatif : 2,5e-4, sur une valeur p d'un glmer de Poisson dont un
  lieu entier pèse 0.
- Des 33 ajustements sans poids nul, 29 rendent le même tableau. Trois
  sont les refus ci-dessus. Le dernier est un rlm `"MM"`, dont le départ
  est tiré au hasard.

Corrections apportées :

- L'assistant des tests comparait deux tableaux en étouffant tous les
  avertissements. Il laisse passer ceux de spicy et exige les mêmes des
  deux côtés.
- Deux tolérances portaient sur le moteur seul et non sur le tableau.
  L'écart des ajustements Gamma à 1e-6 est retiré, et la sentinelle de
  selection compare les coefficients à 1e-4.
- Les trois refus sous tout poids (sections 2, 4 et 6), chacun mesuré
  contre les mêmes lignes répétées.
- Un rlm à poids tous égaux à 1 n'est plus refusé pour l'écriture de
  sa méthode (section 4).
- Le test des glmer Gamma et inverse gaussienne ne réajuste plus le
  modèle pour le BIC à la main, vérifié pour les deux familles.

## Options écartées

- Laisser passer un gam sans terme lisse de famille binomiale : son
  tableau diffère encore (R² ajusté).
- Corriger n, df et BIC de selection plutôt que refuser : hors du
  périmètre du lot, fait le même jour par le lot `sel` (section 7).
- Six assistants de refus, un par classe : un seul, titre, cause et
  remède en arguments.

## Branches que le refus rend inatteignables

- `.nakagawa_r2_positive_refit()` (`R/regression_frame.R`) : la branche
  « the estimates of the model change without them » n'était atteinte
  que par les glmer refusés désormais, et glmmTMB laisse ces lignes de
  côté. Gardée comme garde, testée par un réajustement simulé.
- `.null_reml_loglik_lm()` et le repli `nlme::gls()` du test LRT des
  effets aléatoires sous poids nul (`R/regression_frame.R`) : un lmer à
  poids nuls n'atteint plus `table_regression()`. Appelés directement par
  `test-null_lrt_mixed.R` et `test-masked_names.R`.
- Le refus de CR* sur un gam à poids nuls (`R/vcov.R`) reste atteint : la
  validation passe avant le cadre.

Aucune n'est dans les fichiers de ce lot : rien n'est retiré.

## Étalons

Fichier `tests/testthat/test-rows_zero_weights_engine.R` :

- Pour chaque classe refusée, le refus par le cadre et par
  `table_regression()` (classe, titre, cause et nombre de lignes, aucun
  avertissement de spicy avant), le remède essayé (l'ajustement sans ces
  lignes se tabule) et une sentinelle sur le moteur seul avec la mesure
  du jour et la version du package en commentaire.
- La frontière : glmer Gamma et inverse gaussienne tabulés en épars
  (tableau égal à D à 1e-5, BIC = −2 logLik + ddl log(181), logLik
  de lme4, le même pour Z et D), refusés avec un niveau vidé. Binomiale probit et
  Poisson sqrt tabulés avec un niveau vidé. lmer sans poids nul et à
  poids positifs tabulés.
- rlm : `"case"` écrit tabulé et égal à D, `"inv.var"` écrit ou par
  défaut refusé sous poids nuls. Méthode passée par une variable ou
  abrégée refusée sous tout poids, avec son remède. `"case"` écrit égal
  aux lignes répétées à 1e-8. Sentinelle sur `summary.rlm()` (0,75 %).
- glmer binomiale négative : refusé sous poids nuls comme sous poids
  positifs, que theta soit fixé ou estimé. Tabulé sans poids. Remède
  glmmTMB essayé. Sentinelle contre les lignes répétées (0,307).
- zeroinfl binomiale négative : refusé sous poids nuls, sous poids
  positifs et pour un seul poids différent de 1. Tabulé sans poids, à
  poids égaux à 1 et en Poisson ou géométrique. Remède glmmTMB essayé.
  Sentinelle sur `pscl::bioChemists` (0,83 %).
- selection : tableau égal à D par maximum de vraisemblance (parti
  d'ailleurs compris), refus en deux étapes (lot `sel`). Famille glmer
  non mesurée (une Poisson renommée).

`test-rows_zero_weights_counts.R` : le cas `"engine"` disparaît, ses six
ajustements deviennent des cas `"spicy"` (classe et titre vérifiés).
selection par maximum de vraisemblance passe ensuite dans le cas
`"equal"`, et selection en deux étapes reste `"spicy"` (lot `sel`).
