# ADR 2026-12-18 — AME et divers, suite des lots « lignes du modèle »

**Statut** : décidé sous délégation le 18 décembre 2026, à relire par
Amal. Un lot, quatre fichiers de `R/` (`regression_ame.R`,
`regression_nested.R` pour `nested_wald_change()` seulement,
`regression_frame_stan.R`), un fichier de tests nouveau
(`tests/testthat/test-rows_ame_followup.R`) et des tests ajoutés à
`test-standardize_offset.R`, `test-regression_nested.R` et
`test-regression_ame.R`.

## Contexte

Le rejeu indépendant du lot « données de l'AME » du 17.12
(`dev/_source/2026-12-17/sondes/mesures_relecture/amed/rapport.md`) a
laissé quatre constats hors lot, et la relecture des lots du 17.12 en a
ajouté trois. Chaque point a été rejoué sur l'arbre du lot et sur la
0.14.1 avant d'être corrigé (scripts et sorties dans le scratchpad de
la session, `ame21218/`).

## Décisions

### 1. ivreg ou iv_robust ajusté dans une fonction : les données de l'environnement de la formule

Constat, exécuté : `f <- function(d) AER::ivreg(..., data = d)` avec un
`d` global d'autres lignes. insight évalue le `data` de l'appel dans
l'environnement d'une formule qu'il reconstruit (ivreg, iv_robust,
zeroinfl, hurdle), puis dans l'espace de travail. Il trouvait le `d`
global et le contrôle des données refusait l'AME : « (102 rows now, 96
when fitted). The data frame was probably modified », ce qui est faux.
La 0.14.1 moyennait l'AME sur le `d` global sans un mot : 4,4614 au lieu
de 4,7357 pour `log(lwt)` dans `bwt ~ log(lwt) * age + smoke |
I(lwt^2) * age + smoke` (birthwt, 150 lignes globales contre 189).

Décidé : quand les données trouvées par insight ne passent pas le
contrôle, n'existent pas ou viennent du cadre du modèle, le `data` de
l'appel est relu dans l'environnement de la formule que l'ajustement
garde (`fit$formula`, sinon ses `terms` : ceux de zeroinfl et hurdle
prennent le cadre de la fonction d'ajustement), sur les lignes du cadre
stocké par leur nom (sinon les noms des valeurs ajustées). Ces données
ne servent que si elles passent le même contrôle et que le modèle prédit
sur elles. Elles sont alors attachées par
`marginaleffects::set_modeldata()`. Assistants :
`.ame_formula_env_data()` et `.ame_formula_env_rescue()` dans
`R/regression_ame.R`, appelés aux deux entrées de l'AME (la voie lm et
glm, `extract_ame_rows()`, et la voie du cadre).

Pesée : la voie générale touche toutes les classes du cadre, mais
seulement dans les cas qui échouaient (refus ou données du cadre du
modèle) : un ajustement dont insight trouve les bonnes données ne change
pas. Une voie par classe (ivreg et iv_robust seulement) aurait laissé
zeroinfl et hurdle dans le même défaut (rejoué) pour la même cause. Le
code ajouté fait une soixantaine de lignes.

Limite, rejouée : une formule écrite hors de la fonction (`fm <- y ~ x`
dans l'espace de travail, `f <- function(d) ivreg(fm, data = d)`) a pour
environnement l'espace de travail. Les données locales ne peuvent pas
être retrouvées. Avec un objet global du même nom, l'avertissement dit
maintenant les deux causes possibles (données modifiées ou formule
écrite hors de la fonction) et le remède : écrire la formule dans
l'appel. Le remède a été essayé : l'AME est alors celle du modèle
global.

### 2. Ajustement local à prédicteur transformé

Établi par exécution sur 22 classes (`log()`, `I(x^2)`, `poly()` dans
une fonction, birthwt) : sans objet global du même nom, lm, glm, polr,
clm, glm.nb, betareg, feols (avec et sans effets fixes), rq, rlm, lmer,
glmmTMB, multinom, gam, tobit, zeroinfl, hurdle, logistf, geeglm, lme,
lm_robust (avec et sans grappes), iv_robust et ivreg donnent l'AME du
modèle global quand la formule est écrite dans l'appel et qu'aucune
variable n'entre seulement par une transformation. Avec un objet global
du même nom, ivreg, iv_robust, zeroinfl et hurdle échouaient (point 1).
lmrob n'a pas pu être comparé : son ajustement à `I(age^2)` n'a pas
d'erreurs types, en local comme au niveau global. insight retrouve
alors une variable comme `lwt` sous `log(lwt)` dans le cadre du modèle.

Deux cas échouaient avec le message de marginaleffects (« supply a data
frame via `newdata` », remède hors de portée de `table_regression()`) :

- une variable qui n'entre que par une transformation de plusieurs
  variables (`I(tax / cpi)` dans les instruments d'un ivreg ou d'un
  iv_robust local) : le cadre ne la rend pas. Corrigé par le point 1 :
  les données de l'environnement de la formule sont retrouvées, l'AME
  est égale à celle du modèle global (écart 0 mesuré).
- une formule écrite hors de la fonction, données locales (lm_robust à
  grappes du rejeu, ivreg) : les données ne se trouvent nulle part.
  L'avertissement dit maintenant la vraie cause, « the data of the fit,
  `dd`, are found neither where its formula was written nor in the
  workspace », et le remède essayé (formule écrite dans l'appel).

La 0.14.1 avait les mêmes deux échecs, avec le même message d'amont.

### 3. feglm et fepois à effets fixes : le refus est gardé

Exécuté : la 0.14.1 omettait la colonne avec l'avertissement d'amont.
Le code d'aujourd'hui refuse l'appel (`spicy_invalid_input`) quand aucun
modèle du tableau n'a d'AME et laisse la colonne vide sans message
dans un tableau mixte (un feglm à effets fixes à côté d'un feglm sans
effets fixes). C'est la convention de toutes les classes sans AME du
registre (coxph, glmmTMB REML, IV fixest sans régresseur exogène, plm
IV ; mlogit et flic jusqu'au 2026-12-29) : le garde `supports$ame` de
`table_regression()`.

Le changement depuis la 0.14.1 était voulu : commit d857fcff (4 novembre
2026), entrée NEWS « `table_regression()` now refuses … the AME … of a
fixest GLM with fixed effects », test « a fixest GLM with fixed effects
has no AME, and the refusal says why » de
`test-regression_frame_fixest.R`, cellule « no for a GLM with fixed
effects » du registre vérifiée par `test-ame_registry_guard.R`. Rien
n'est changé. Le test nouveau fixe le refus sur CPS1985 et le tableau
sans AME.

Reste à Amal : la consigne pose qu'une sortie impossible est omise avec
un avertissement quand le reste du tableau est juste et qu'un refus se
justifie quand la demande n'a pas de sens. L'AME d'un feglm à effets
fixes a un sens (marginaleffects ne sait pas en donner l'incertitude).
La règle actuelle de toutes les classes est le refus. La colonne vide
sans message d'un tableau mixte vaut pour toutes ces classes.

### 4. `.ordinal_offset_ame()` sur les données vérifiées

Constat, exécuté : la fonction relisait les données par
`insight::get_data()` puis `complete.cases()` sur les variables des
termes et prenait les poids de toutes ces lignes. Avec des poids nuls
sur la mère la plus âgée et la plus jeune, le pas de la pente
(1e-4 fois l'étendue de `age`) était pris sur des lignes qui ne sont pas
des observations : erreur type à 2,5e-7 (relatif) du modèle réajusté,
estimation à 1,8e-10. Un `subset` par un vecteur local à la fonction
(`keep <- dat$ftv < 3`) n'est pas appliqué par insight : l'AME était
refusée avec la fausse cause des « données modifiées », offset ou non
(la 0.14.1 la moyennait sur les 189 lignes : 0,3 % d'écart avec offset,
0,9 % sans).

Décidé : `.ordinal_offset_ame()` reçoit les données que
`avg_slopes()` a reçues (`data = step_data`), contrôlées par
`.ame_data_check()` et réduites aux lignes de poids positif par
`.ame_positive_data()`, avec leurs poids (`.ame_wts_on()`). Le `subset`
local est retrouvé par le point 1 (lignes du cadre du modèle par leur
nom). Les deux cas donnent le tableau du modèle réajusté (écart 0).

Vu en le rejouant : le même `subset` local touchait lm, glm et toute
classe. lm et glm étaient refusés avec la fausse cause. La 0.14.1
moyennait l'AME sur toutes les lignes (1,2 % d'écart sur l'AME de `age`
d'un lm à interaction, birthwt). betareg était déjà juste. lm et glm
sont corrigés par la même voie, d'où l'appel à la seconde entrée.

### 5. Réajustement mixte sous `subset` seul : tests de régression

Le correctif est dans la base (NEWS du 17.12). Ajoutés pour glmer
(Poisson) et glmmTMB (Poisson, gaussien), `subset = g > -1.5` sur une
variable du modèle, ajustements sans avertissement : `standardized =
"refit"` égale le modèle réajusté sur les lignes standardisées du cadre
(1e-6). Exécuté sur la 0.14.1 : x = 0,3972 et g = 0,2573 au lieu de
0,3901 et 0,2751 (glmer), 0,5141 et 0,4158 au lieu de 0,5099 et 0,4213
(glmmTMB gaussien).

### 6. F de Wald d'une paire emboîtée : un avertissement quand le bloc est singulier

Constat, exécuté : glm `low ~ age + lwt` puis `+ smoke + ptl + ht + ui`
(birthwt), `vcov = "CR1"`, grappes `race` (3 grappes). Le bloc des
quatre coefficients ajoutés est de rang 2. `solve()` échouait,
l'erreur était avalée et la statistique restait vide sans un mot (0.14.1
aussi). Demander les jetons de changement donnait ensuite l'erreur
générique « have no value for any model in the table ».

Décidé : `nested_wald_change()` émet un avertissement `spicy_fallback`
qui dit la paire, le nombre de coefficients ajoutés, le rang du bloc et
le remède (plus de grappes ou un autre `vcov`, moins de coefficients
ajoutés d'un modèle au suivant). Les deux remèdes ont été essayés : HC1
donne le test, et un seul coefficient ajouté sous CR1 aussi.
`warn_nested_pair_skipped()` n'est pas réutilisé : sa phrase dit que
toutes les lignes de changement sont vides, alors qu'ici l'AIC, la
déviance et le R² restent, et son indication parle de données
différentes. L'avertissement suit la forme de ses voisins.

Le rang se lit par `qr()` avant l'appel de `solve()`, qui ne s'arrête
que si le conditionnement réciproque passe sous la précision de la
machine. Pour ce bloc il vaut 7e-17 sur Windows. Une autre plateforme
peut le voir au-dessus de 2e-16 : `solve()` rendrait alors un nombre
sans valeur, sans avertissement (relecture du 18.12).

Ajout à l'intégration (18.12). Un bloc qui n'est pas fini n'a pas de
rang : `qr()` s'arrête dessus et `solve()` rend NaN sans un mot. Il est
dit à part (« is not finite », remède « Use another `vcov` »). Mesuré :
la matrice HC3 d'un lm dont une observation a un levier de 1 est NaN
partout (sandwich 3.1-3, qui émet son propre avertissement). Le nombre
de coefficients s'écrit « coefficient(s) », comme dans les autres
messages du package.

### 7. brmsfit gaussien pondéré : la réponse de `y | weights(w)`

Constat, exécuté sur une fixture nouvelle (`brms_gaussian_weights`,
birthwt, poids 0,5 à 2) : `insight::find_response()` rend `bwt` et `w`,
la lecture exigeait un seul nom et les bêtas étaient refusés avec la
cause « the numeric response … could not be recovered ». Même refus
dans la 0.14.1.

Décidé : la réponse est lue dans le côté gauche de la formule brms sans
ses termes d'addition (`all.vars(brms::brmsterms(fit$formula)$respform)`).
Les bêtas `posthoc`, `basic` et `smart` sont rendus : 0,06967709 pour
`age` en `posthoc`, égal à la médiane des tirages fois sd(age) / sd(bwt)
calculée à la main. `standardize_lm.R` et `standardize_glm.R` ne sont
pas touchés : le refus venait de `regression_frame_stan.R`.

## Étalons

Dans `tests/testthat/test-rows_ame_followup.R`, sauf mention :

- ivreg et iv_robust à interaction ajustés dans une fonction, objet
  global du même nom : tableau égal au modèle global (1e-8). AME de
  `log(lwt)` 4,73574505182 et de `age` 8,29780167855, erreur type de
  l'AME de `age` 10,02478409948 (ivreg) et 12,30003395805 (iv_robust) :
  `marginaleffects::avg_slopes()` appelé seul sur le modèle global.
  Tolérance 1e-6 sur les erreurs types (dérivée numérique d'amont).
- formule écrite dans l'espace de travail : avertissement qui nomme les
  deux causes, remède essayé.
- ivreg et iv_robust locaux à instrument `I(tax / cpi)` (CigarettesSW) :
  égaux au modèle global, −0,0117324149180 et 0,0195484814464 par
  `avg_slopes()` seul.
- lm_robust à grappes, formule hors de la fonction : avertissement à la
  vraie cause, sans « newdata ». Remède égal au modèle global.
- feglm et fepois à effets fixes : refus, tableau sans AME égal aux
  coefficients.
- polr à offset, `subset`, `NA` dans le modèle et hors du modèle,
  `na.exclude`, poids nuls aux extrêmes de `age` : égal au modèle
  réajusté, pente et écart type. AME de `age` par la dérivée exacte
  des probabilités de catégorie, pondérée (1e-6, différence centrée).
- polr avec et sans offset, `subset` par un vecteur local : égal au
  modèle sur les lignes filtrées.
- brms gaussien pondéré (local, Stan) : facteurs d'échelle et bêtas à la
  main.
- `test-standardize_offset.R` : glmer et glmmTMB sous `subset` seul.
- `test-regression_nested.R` : avertissement, rang 2, statistique vide,
  remèdes. Wald d'un coefficient sous CR1 égal à b² / V à la main.
- `test-regression_ame.R` : les appels directs de
  `.ordinal_offset_ame()` passent les données.
