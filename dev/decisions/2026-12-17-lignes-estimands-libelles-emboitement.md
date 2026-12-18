# ADR 2026-12-17 — Lignes manquantes : emboîtement des modèles mixtes, RMST d'un coxph à `cluster()`, libellés d'un cph, titre d'une sélection en deux étapes

**Statut** : décidé sous délégation le 17 décembre 2026 (lot `misc2`
des lots « lignes du modèle »), à relire par Amal.

## Contexte

Les sondes du 17.12 (`dev/_source/2026-12-17/rapports/rows_audit_B.md`
et `rows_audit_C.md`) ont relevé quatre sorties perdues quand un modèle
a laissé des lignes de côté. Aucune ne donnait un nombre faux : une
sortie disparaissait sans message ou avec un message qui accusait
l'utilisateur. La règle commune des lots : les lignes d'un modèle se
lisent dans l'ajustement, aucun repli silencieux, un message dit la
vraie cause, l'étalon est métamorphique (le tableau de l'ajustement
« sale » égale celui du même modèle ajusté sur les lignes propres).

## Décisions

### 1. Deux modèles mixtes emboîtés sur les mêmes lignes se comparent

`anova.merMod` et `anova.glmmTMB` comparent le texte des arguments
`data` et `subset` des deux appels. Deux `lmer` ajustés sur les mêmes
77 lignes, le petit avec `subset = age > 8 & !is.na(Sex)` et le grand
avec `subset = age > 8`, étaient refusés (« all models must use the
same subset ») et spicy avalait l'erreur : pas de ΔAIC, de ΔBIC, de
Δχ² ni de p. Sous CR1, le F de Wald restait et ΔAIC, ΔBIC disparaissaient.

- Quand `anova()` refuse, spicy vérifie la condition elle-même : les
  deux modèles ont été ajustés sur les mêmes données
  (`nested_same_data()`, critère revu le soir même, voir le point 5).
  Si elle tient, la
  comparaison est redemandée à `anova()` avec une copie locale du
  second ajustement dont l'appel porte les `data` et `subset` du
  premier (`nested_with_call_data()`). Les statistiques restent celles
  d'`anova()`, réajustement en ML compris. Aucune formule n'est
  recopiée dans spicy.
- Vérifié par exécution : la comparaison réussit après `rm()` des
  données de l'environnement d'ajustement. `refitML()` travaille sur
  les structures de l'ajustement et ne réévalue aucune donnée.
- Dans tous les autres cas où `anova()` échoue, les lignes de
  changement de la paire restent vides avec un avertissement
  `spicy_fallback` qui cite la raison d'`anova()`
  (`warn_nested_pair_skipped()`). Le même avertissement remplace les
  deux autres échecs avalés du fichier qui faisaient disparaître une
  sortie demandée : la voie des moindres carrés (`compute_one_pair_lm()`, que l'entrée publique n'a atteinte
  sur aucune paire essayée : la validation refuse avant)
  et celle des régressions quantiles (`compute_one_pair_rq()`, non
  atteignable par l'entrée publique, `nocov`).

Options pesées. Recalculer le χ² à partir des `logLik()` aurait été
plus court, mais aurait recopié dans spicy le réajustement en ML et le
tri des modèles d'`anova()`. Refuser la paire aurait été honnête mais
aurait puni la bonne pratique (aligner l'échantillon du petit modèle
sur celui du grand). La copie de l'appel garde `anova()` comme seule
source des nombres.

Taille : 128 lignes ajoutées et 22 retirées dans `R/regression_nested.R`,
commentaires compris.

Laissés tels quels (lus) : `has_usable_loglik()` (prédicat, pas une
sortie), `fixed_terms_key()` (`nocov`), le `solve()` du test de Wald
(`error = function(e) NA_real_`, une matrice singulière laisse le F de
Wald vide sans message), `rms_signed_lr_change()` (sert au contrôle du
signe).

### 2. RMST et différence de risque d'un coxph à `cluster()`

`.estimand_keep_fitted_rows()` prenait les variables de
`formula(fit)`, d'où coxph retire `cluster(g)`, et filtrait par
`complete.cases()`. Les lignes où `g` manquait restaient, et la table
refusait le modèle (« Recovered 228 complete rows; the fit used 224 »,
avec, sans `subset`, le conseil faux « The data frame was probably
modified »).

- Les lignes se lisent dans l'ajustement : les noms de lignes de son
  cadre (`model.frame(fit)`, qui refait `subset` et les valeurs
  manquantes de toutes les variables lues), moins les lignes que nomme
  son `na.action`. Les poids viennent du même cadre (`(weights)`).
- survreg : son `model.frame()` oublie `cluster()` et garde les 228
  lignes, mais son `na.action` nomme les quatre lignes retirées. La
  soustraction couvre ce cas (vérifié par exécution).
- `.estimand_apply_subset()` disparaît : `model.frame()` applique le
  `subset` comme l'ajustement l'a fait.
- Le message de refus ne garde qu'une cause, la seule possible
  maintenant : des données modifiées depuis l'ajustement. Un cadre qui
  ne peut pas être refait est refusé par un message qui dit pourquoi
  (`.estimand_abort_frame()`, revu au point 5).
- Le `tau = "minmax"` lit les temps observés sur les mêmes lignes.
- Termes spéciaux vérifiés par exécution : `strata()` et `offset()`
  restent dans le cadre et ses lignes, `frailty()` et `tt()` sont
  refusés avant, les données début-fin aussi.

Taille : 75 lignes ajoutées et 92 retirées dans
`R/regression_survival_estimands.R` (la fonction de sous-ensemble
retirée).

### 3. Niveaux des facteurs d'un ajustement rms

`.spicy_get_xlevels()` passe par `model.frame()`, qui échoue sur un
cph qui a perdu des lignes (`survival:::model.frame.coxph` nie le
`na.action`, que rms garde comme une liste de classe `"delete"`).
L'interaction s'affichait `age:sexf`.

- Les niveaux se lisent dans `fit$Design$parms`, pour chaque variable
  que rms code `"category"` (`.reg_rms_xlevels()`). Les autres entrées
  (un logique) restent celles de la lecture générique.
- ols, lrm et Glm lisaient déjà leurs niveaux, `model.frame()` marche
  sur eux : même texte avec et sans ligne manquante (vérifié).

Taille : 25 lignes dans `R/regression_interactions.R`.

### 4. Titre d'une sélection en deux étapes

Un ajustement en deux étapes ne garde pas `termsO`. spicy lisait
`fit$call$outcome[[2L]]`, un symbole quand la formule est un objet, et
le titre disait « outcome ».

- Les termes de chaque équation se lisent dans le cadre de `heckit()`,
  environnement des termes du `lm()` de la seconde étape (`mtS`,
  `mtO`), ce que la lecture des données de la même fonction faisait
  déjà (`mfS`, `mfO`). Une formule écrite dans l'appel reste le dernier
  recours, et un symbole de l'appel n'est jamais évalué.
- Le titre et l'étiquette de l'équation de sélection passent par la
  même fonction (`.selection_equation_terms()`).

Taille : 30 lignes ajoutées et 19 retirées dans
`R/regression_frame_flexsurv_selection.R`.

### 5. Reprise après le rejeu indépendant (17 décembre, soir)

Le rejeu (`dev/_source/2026-12-17/sondes/mesures_relecture/misc2/rapport.md`)
a trouvé sept défauts. Ils sont corrigés ainsi.

**Contrôle des lignes retrouvées pour les estimands.** Les noms de
lignes ne suffisent pas. Des données réordonnées puis renommées
(`rownames(d) <- NULL`) font tomber les noms de l'ajustement sur
d'autres lignes. Le tableau calculait alors sans message (différence de
risque −0,053378 au lieu de −0,053279).

- Après la lecture des lignes, `.estimand_check_rows()` compare ce que
  l'ajustement a gardé du jour où il a été fait : la réponse (`fit$y`),
  le prédicteur linéaire (`fit$linear.predictors`, décalage compris) et
  les poids (`fit$weights`). Tolérance relative 1e-8.
- Le prédicteur linéaire d'un coxph est centré par une seule constante,
  la même dans toutes les strates. Mesuré avec `strata(eye)`,
  `offset()`, `cluster()` et des poids : l'écart vaut −0,8068 partout.
  La comparaison se fait donc à cette constante près.
- Le `predict()` d'un survreg laisse le décalage de côté sur des données
  nouvelles (mesuré : l'écart était exactement le décalage). Le contrôle
  l'ajoute ou accepte la prédiction telle quelle si elle égale déjà
  celle de l'ajustement.
- Un écart arrête avec un message unique (`.estimand_abort_rows()`) qui
  dit ce qui diffère (réponse, prédicteur linéaire, poids, nombre de
  lignes) et donne la cause vraie : des données modifiées depuis
  l'ajustement.
- Cas refusés maintenant : données réordonnées puis renommées, avec ou
  sans `NA`, avec ou sans `model = TRUE`, pondérées ou non, coxph et
  survreg. Prédicteur modifié. Poids modifiés.

**Sous-ensemble numérique répété.** `subset = c(1:300, 1:40)` nomme la
seconde copie de la ligne « 1 » « 1.1 ». Un nom absent des données se
ramène à son nom de base, le nom entier passant d'abord
(`.estimand_match_rows()`). Le contrôle des lignes garde ensuite la
correspondance.

**Message d'un cadre qui ne se refait pas.** `.estimand_abort_frame()`
teste d'abord si les `data` de l'appel s'évaluent. Sinon, le message dit
que les données ne sont plus disponibles (modèle ajusté dans une
fonction, objet supprimé ou renommé). Le `subset` n'est accusé que dans
deux cas. Dans le premier, les données s'évaluent et lui ne s'évalue
pas. Dans le second, c'est un vecteur logique gardé hors des données qui
n'a plus une valeur par ligne (lignes retirées depuis l'ajustement). Ce
second cas est celui que testait déjà `test-survival_estimands.R`. Son
message est gardé.

**Paires emboîtées : mêmes données.** Le critère devient : même nombre
de lignes et égalité de toute colonne que les deux cadres partagent
(`all.equal(check.attributes = FALSE)`). La réponse, `(weights)` et
`(offset)` en font partie. Des poids absents valent des poids à 1. Les
noms de lignes ne se comparent plus. Seules les colonnes de données se
comparent : les variables des `terms` du cadre, plus `(weights)` et
`(offset)` (`nested_frame_columns()`). Le cadre d'un mlogit garde aussi
`probabilities` et `linpred`, qui changent d'un modèle à l'autre sur les
mêmes données. Sans ce filtre, la paire mlogit de
`test-regression_nested.R` était écartée à tort.

- Le cadre est celui que l'ajustement a gardé (`fit$model`, `fit@frame`,
  `fit$frame`). Pour lme et gls, les variables des formules lues dans
  les données que nlme garde (`nested_nlme_frame()`, qui passe par
  `.nlme_get_data()`). Sinon le cadre refait, s'il a autant de lignes
  que l'ajustement. Sinon la réponse gardée (`fit$y`).
- Sans cadre ni réponse, rien de plus que la garde sur n. Aucun refus
  nouveau faute de cadre.
- La garde s'applique à toutes les paires, avant toute statistique
  (`compute_nested_comparisons()`). Une paire écartée garde des lignes
  de changement vides et un avertissement `spicy_fallback` qui nomme ce
  qui diffère.
- Mesuré sur la 0.14.1 : deux lm, deux glm, deux gls, deux rq et deux
  ols ajustés sur des lignes différentes de même n étaient comparés sans
  message (F = 172,28 pour la paire de lm). Deux lme aussi dans le code
  poussé (χ² = 82,34).
- Laissé : deux jeux de données identiques mais rangés dans un autre
  ordre se comptent comme différents. L'avertissement nomme alors une
  variable dont les valeurs diffèrent ligne à ligne.

**Prédicteur logique d'un cph qui a perdu des lignes.** La cause est la
même que pour les niveaux des facteurs : `model.frame()` échoue sur un
cph dont le `na.action` est une liste de classe `"delete"`. Les
prédicteurs logiques se lisaient dans ce cadre. `.rms_model_frame()`
refait le cadre sans `na.action` et garde ses lignes complètes. Il sert à
`.rms_logical_vars()` et à `.augment_xlevels_with_logicals()`. Dans la
0.14.1, un logique de cph n'avait d'en-tête ni avec ni sans ligne
perdue.

### 6. Relecture du 18 décembre

La relecture a rejoué le lot sur d'autres données (`lung`, `diabetic`,
un jeu simulé de 400 lignes) et classe par classe. Elle ajoute cinq
corrections.

**Un survreg avec `offset()` : les courbes ignoraient le décalage.**
Défaut publié dans la 0.14.1, sans rapport avec les lignes. Mesuré sur
`lung` avec un décalage de 0,4 × `ph.ecog` : différence de risque à 365
jours −0,1518 au lieu de −0,1441, dRMST à 500 jours 60,05 au lieu de
53,33.

- Cause : `predict.survreg()` met le décalage à 0 sur des données
  nouvelles (lu dans la source de survival 3.8.13, `offset <- 0`, et
  mesuré : l'écart au prédicteur linéaire de l'ajustement vaut
  exactement le décalage). Le coxph n'est pas touché, son tableau égale
  la g-computation refaite par `survfit()`.
- `.survreg_lp()` rend le prédicteur linéaire sur des données
  nouvelles, décalage compris (`.survreg_offset()`).
- La convention de `predict()` se lit sur les lignes de l'ajustement,
  où le prédicteur linéaire est connu
  (`.survreg_predict_drops_offset()`). Un survival futur dont le
  `predict()` compterait le décalage ne le recevra pas deux fois.
- Option écartée : refaire `X b` par `model.matrix()`. C'était recopier
  `predict()` (niveaux, contrastes, `predvars`) pour un seul terme.

**Données réordonnées : le refus est nécessaire pour un coxph.**
`basehaz()` relit les données courantes et marie les prédicteurs
linéaires gardés aux temps du nouvel ordre. Mesuré sans aucun `NA` :
le risque de base s'écarte jusqu'à 0,0019 et la différence de risque
passe de −0,041236 à −0,041190, dans la 0.14.1 aussi. Pour un survreg
l'estimation ne dépend pas de l'ordre (seule l'erreur type du bootstrap
change avec le tirage). Le refus reste le même pour les deux classes :
un seul contrôle, une seule phrase.

**Une réponse ou un prédicteur linéaire qui ne se calcule pas.** Le
contrôle disait alors que les prédicteurs « ne donnent pas le
prédicteur linéaire de l'ajustement », ce qui n'était pas la cause. Il
arrête maintenant avec l'erreur d'origine (« cannot be computed: … »).

**Paires emboîtées de fixest.** Un ajustement fixest ne conserve ni
cadre ni réponse, et le contrôle le laissait passer : deux `feols()` sur des
lignes différentes de même n étaient encore comparés (Δχ² = 1,11 sur
le jeu simulé).

- La réponse se relit dans l'ajustement : valeurs ajustées plus
  résidus, ceux de la seconde étape pour un IV (`iv_residuals`).
  Vérifié par exécution sur feols, feols à effets fixes, fepois, feglm,
  fenegbin, femlm et un IV : écart nul ou de l'ordre de 1e-16. Un
  ajustement `lean` ne garde rien et n'est pas contrôlé.
- Sans cadre, les poids gardés se comparent aussi
  (`nested_fit_weights()`). Pour fixest ils se lisent dans
  `fit$weights` : `weights()` y rend aussi les lignes écartées.
  `weights()` complète de même ceux d'un ajustement `na.exclude`. Des
  poids qui ne comptent pas une valeur par ligne utilisée ne sont pas
  lus, pour ne pas écarter une paire à tort.

**Une colonne caractère et le facteur qu'on en tire.** Deux modèles
ajustés avant et après `d$g <- factor(d$g)` étaient écartés (« the
values of `g` differ »). Les valeurs sont les mêmes : la comparaison se
fait en caractères quand un seul des deux est un facteur.

Deux précisions de texte. La phrase de la réponse nomme l'ordre des
lignes parmi les causes (« other rows, rows in another order, or other
values »), puisque deux jeux identiques rangés autrement restent
écartés. Le commentaire de `nested_data_mismatch()` dit qu'une classe
sans cadre gardé a son cadre refait depuis les données de l'appel
telles qu'elles sont aujourd'hui.

Branches restées sans test après la reprise : toutes couvertes par la
section 9 de `test-rows_misc.R`, sauf deux `nocov` justifiés dans le
code (second échec du même `model.frame()` dans `.rms_model_frame()`,
voie rq non atteignable par l'entrée publique).

Rejoué sur la 0.14.1 pour NEWS : paires de lm et de glm sur des lignes
différentes de même n comparées sans message (F = 57,29 et Δχ² = 8,87
sur le jeu simulé), estimands d'un coxph sur données réordonnées
calculés sans message, décalage d'un survreg ignoré.

À signaler en amont (rien n'est posté sans accord) :
`predict.survreg(newdata =)` ignore `offset()`.

## Étalons

Voir `tests/testthat/test-rows_misc.R`. Chaque point a son test
métamorphique et une valeur calculée à part :

- lmer : `anova()` des deux modèles ajustés sur les 77 lignes propres,
  AIC 332,06 et 320,63, BIC 341,44 et 334,69, χ² = 15,433 à 2 ddl,
  p = 0,00045. Même table sous CR1. glmmTMB contre son `anova()`. Une
  paire dont les lignes diffèrent et une dont les réponses diffèrent
  finissent sur l'avertissement.
- coxph : dRMST et différence de risque (bootstrap à graine fixée) du
  modèle avec `subset` et `cluster()` manquant égaux à ceux des lignes
  propres. Différence de risque à 365 jours refaite à la main par
  `basehaz()` et `predict(reference = "zero")`. Survreg idem.
- cph : même texte de tableau avec et sans ligne manquante, pour cph,
  ols, lrm et Glm.
- sélection : même titre, formules écrites ou passées en objets, en
  deux étapes et en ML. `heckit()` avec ses formules en objets.

Ajoutés à la reprise (même fichier, données `diabetic`, `pbc`,
`MathAchieve`, `RandHIE`) :

- coxph pondéré à grappe manquante, poids entiers puis non entiers avec
  `subset` : égal au modèle propre et à la g-computation refaite par
  `survfit()`, dRMST −0,469732 et différence de risque 0,017112 (poids
  entiers), 1,200045 et −0,043737 (non entiers).
- `strata()` et `offset()` avec grappe manquante : égaux au modèle
  propre. L'offset aussi contre la g-computation refaite.
- refus de données réordonnées et renommées (cinq ajustements), d'un
  prédicteur modifié et de poids modifiés.
- sous-ensemble numérique répété : égal au modèle ajusté sur les données
  déjà répétées, dRMST 0,211314 et différence de risque −0,007661 refaits
  par `survfit()`. Avec grappe manquante aussi.
- trois messages de cadre : données locales disparues (avec et sans
  `subset`), colonne de `subset` supprimée, vecteur de poids supprimé.
- paires écartées avec la cause : deux lm et deux lme sur des lignes
  différentes de même n, un prédicteur partagé modifié dans une copie,
  des poids différents.
- paires comparées et égales au modèle propre : copie des données,
  tibble de données à lignes nommées, données déjà filtrées, modèles
  ajustés dans une fonction après `rm()`, chaîne de trois lmer, glmer,
  lme en ML. χ² = 76,739 refait par `anova()`.
- cph avec un prédicteur logique, seul et en interaction : même texte
  que le modèle propre, en-tête « lg: » et ligne « TRUE × age ».

Ajoutés à la relecture du 18 décembre (section 9 du fichier) :

- survreg avec décalage : dRMST 53,330365 et différence de risque
  −0,144123, refaits à part avec `X b` plus le décalage, égaux au
  tableau. Avec grappe manquante, égal au modèle propre.
- ajustements faits avec `y = FALSE` (coxph et survreg) : égaux aux
  ajustements par défaut et toujours refusés après un prédicteur
  modifié.
- refus d'une réponse ou d'un prédicteur linéaire qui ne se calcule
  pas, puis d'un modèle ajusté sans `data` dont une variable a disparu.
- paires : caractère puis facteur comparés (F égal à celui de la paire
  de même type), décalages différents, gls sur d'autres lignes, cadre
  refait d'un lm sans `model`, ajustements sans cadre (réponse, nombre
  de lignes, poids), fixest (réponse relue pour quatre ajustements,
  paire écartée, paire comparée, poids différents).
