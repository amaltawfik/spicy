# ADR 2026-12-18 — Grappe hors du modèle d'un lmer, colonne AME vide, refus avec leur cause

**Statut** : points 22 et 23 de la liste du 18.12, approuvés par Amal.
Messages vus en passant et variance en grappes d'un multinom pondéré :
décidés sous délégation le 18 décembre 2026 (lot `divers`), à relire par
Amal. Scripts et sorties des sondes : scratchpad de la session,
`divers1218b/` (`p22_*.R`, `p23_replay.R`, `p_misc.R`, `p_mw*.R`,
`p_warn.R`, `p_hc.R`), chacun joué sur l'arbre du lot, sur la base
`763ce4c8` et sur la 0.14.1.

## 1. lmer : une colonne de grappe hors du modèle se lit dans les données de l'appel

Constat, exécuté. `cluster = ~cl` ou `"cl"` sur un lmer dont `cl` n'est
pas une variable du modèle (`lme4::sleepstudy`, paires de sujets) était
refusé comme « unknown variable », dans la base comme dans la 0.14.1.
`cluster_lookup_data()` lisait l'appel par `fit$call`, qui échoue sur un
objet S4 (« $ operator not defined for this S4 class ») : les données de
l'appel n'étaient jamais cherchées. Le vecteur et `~Subject` passaient.

glmer et glmer.nb n'ont pas de variance en grappes (registre :
« classical »). Leur refus de `CR1` ne change pas. Sous la variance
classique, la même colonne était refusée comme « unknown variable ». Elle
reçoit maintenant l'avertissement commun (« the cluster vector is
ignored », `spicy_ignored_arg`). glmmTMB lit déjà la colonne (objet S3) :
`~cl` égale le vecteur.

Décidé : l'appel se lit par `stats::getCall()`, qui rend `fit@call` pour
un merMod et `fit$call` sinon (`getCall.default()` est
`getElement(x, "call")`). Méthodes de `getCall()` chargées par les
classes du registre : `brmsfit` (rend la formule, qui n'a pas d'élément
`data`) et `lh_robust` d'estimatr (hors registre). Aucune autre classe ne
change de lecture.

Le reste passe par les assistants de la fiche
`2026-12-18-lignes-grappes-suite.md`, section 1 : lecture par les noms,
contrôle des valeurs contre le cadre gardé (`.fit_keeps_frame()` vaut
TRUE pour un objet S4), refus quand les lignes diffèrent. Rien n'est lu
par position sans contrôle.

Étalon (`test-cluster_merMod_and_refusals.R`) : `~cl`, `"cl"` et le
vecteur donnent le même tableau, égal à `clubSandwich::vcovCR()` appelé
seul (écart 0) : CR2 7,979665 et 1,658640 ; CR1 7,934026 et 1,656203.
Égaux aussi (1e-10) avec `subset`, `NA`, `na.exclude`, `subset` + `NA`,
un tibble avec `subset`, un modèle ajusté dans une fonction, des données
triées après l'ajustement dont les noms sont gardés. Refusés : les
données triées et renumérotées (« are not those the model was fitted
on », le remède du vecteur essayé), la formule écrite hors de la fonction
(l'indication de `.cluster_data_unfound_hint()`, le vecteur essayé). Un
lmer pondéré est refusé par clubSandwich (« Models with prior weights are
not currently supported ») sous `~cl` comme sous le vecteur : rien de
propre à la lecture.

## 2. Colonne AME vide d'un modèle sans AME : un avertissement par tableau

Constat, exécuté. `list(glm, coxph)`, `list(glm, mlogit)`,
`list(glm, feglm à effets fixes)` sous `show_columns = c("b", "se",
"ame", "ame_se")` : les cellules AME du second modèle restaient vides sans
un mot pour coxph et mlogit, dans la base et dans la 0.14.1. Dans la
0.14.1, le feglm levait l'avertissement d'échec du calcul de
marginaleffects. La base le range dans les classes sans AME
(`supports$ame`), sans message.

Décidé : `.warn_ame_columns_empty()` (`R/table_regression.R`), appelé
par le garde de la colonne AME quand au moins un modèle la remplit.
Classe `spicy_fallback`, celle de l'avertissement voisin qui laisse une
colonne AME vide quand le calcul échoue. Un seul message par tableau, qui
nomme les modèles comme les autres messages (« Model 2 (`coxph`) », ou
le nom donné dans la liste) et dit que leurs cellules restent vides. La
raison suit quand le cadre la connaît, reprise du refus voisin en une
phrase : coxph (colonnes RMST et différence de risques), glmmTMB REML
(réajuster avec `REML = FALSE`), IV fixest sans régresseur exogène,
fixest à effets fixes et `lean = TRUE`, GLM fixest à effets fixes, plm
instrumenté, `flic` (qui a un AME depuis le 2026-12-29). Sinon une ligne
renvoie au registre
(`?table_regression_models`, colonne AME) et nomme les classes.

Un cadre qui ne déclare pas d'AME mais en porte les lignes n'est pas
compté : la colonne univariable de `table_regression_uv()` (son cadre a
`supports$ame <- FALSE`, ses AME viennent des ajustements qu'il
regroupe). Le critère est donc « pas de capacité et aucune ligne
`estimate_type == "ame"` ».

Vérifié par exécution : console, `output = "long"` et `"data.frame"`
donnent le même avertissement, une fois. Aucun avertissement sans jeton
AME, pour deux glm ou pour `table_regression_uv()`. `layout =
"stacked"` : chaque panneau est le tableau de son modèle seul, et le
panneau du coxph est refusé par le garde des jetons Cox, avant et après
(non changé). Un tableau dont aucun modèle n'a d'AME reste refusé.

Pesée. Refuser le tableau mixte aurait retiré un usage courant (un
glm et un Cox côte à côte). Une note sous le tableau aurait demandé une
clé i18n par raison pour une information qui concerne l'appel. Le
message tient en une fonction de 70 lignes, sans calcul.

## 3. Refus avec leur cause (vus en passant)

Chaque cas est rejoué sur la base et sur la 0.14.1 (mêmes sorties, sauf
mention), puis le remède est essayé.

- **multinom sur une matrice de comptes**, `CR1` : `sandwich::vcovCL()`
  échouait sur « invalid 'ncol' value (< 0) ». Cause, lue dans
  `sandwich:::estfun.multinom()` : les catégories viennent de `fit$lev`,
  qu'un tel ajustement n'a pas. `.refuse_cr_multinom_counts()`
  (`R/vcov.R`, `spicy_unsupported_vcov`) refuse avant l'appel. Remède :
  une ligne par observation et par catégorie de compte positif, le
  compte en poids. Essayé : mêmes coefficients (6,7e-16). Le tableau est
  égal à la variance des comptes calculée à la main (score d'une ligne de
  comptes, Σ_j (y_j − n p_j) x, sommé par grappe) et à `vcovCL()` sur les
  données dépliées : 0,09707556 ; 0,08906437 ; 0,08160167 ; 0,07960814.
  Ce remède n'était juste qu'avec la correction du point 4.
- **lme à `keep.data = FALSE`**, `CR*` : clubSandwich échouait sur « no
  applicable method for 'droplevels' … NULL » (`vcovCR()` seul échoue de
  même). `.refuse_cr_nlme_no_data()` refuse avant l'appel quand
  `fit$data` est NULL (`keep.data = FALSE` ou appel sans `data`).
  Remède essayé : réajusté avec ses données, CR2 égal à `vcovCR()` seul
  (0,7752462 ; 0,07125327).
- **multinom à `summ` non nul** : 11 lignes groupées pour 189
  observations. La colonne lue par son nom était refusée sur sa longueur
  par un texte qui accusait les données (base). Le vecteur des 189
  observations, par un texte qui proposait le nom de colonne, qui
  échouait aussi. `.multinom_grouped_rows()` (`R/abort.R`) donne la
  cause et le remède aux deux refus (`.check_read_cluster_length()`,
  `.check_cluster_length()`). L'appel est lu sans être évalué : seul un
  nombre littéral autre que 0 déclenche ce texte. Un `summ` passé par un
  nom (`summ = s`) peut valoir 0 et rien n'est affirmé sur lui : s'il
  vaut 0 la grappe est lue, sinon le refus général sur la longueur reste
  (relecture du coordinateur, 19.12, testé dans les deux cas). Remède essayé : sans `summ`, mêmes
  coefficients (8e-16), CR1 égal à `vcovCL()` seul.
  Intégration du 19.12 : ce texte est retiré et `.multinom_grouped_rows()`
  n'existe plus. Le refus de `summ` du lot multinomiaux
  (`.refuse_multinom_summ()`, `dev/decisions/2026-12-18-mblogit-mlogit-pondere.md`)
  passe dans `.refuse_out_of_scope_model()`, avant la lecture de
  `cluster`. Il répond pour toute valeur de `summ` autre que 0, littérale
  ou non, et le test du lot l'attend désormais.
- **Tri univarié, grappe en data frame** : le refus parlait de listes par
  modèle. `.screen_check_cluster()` appelle `.abort_cluster_type()`, avec
  `vector_only = TRUE` : ces tableaux ne prennent qu'un vecteur d'une
  valeur par ligne de `data`, et le texte commun aurait proposé une
  formule qu'ils refusent. Une formule reçoit le même refus. Une liste
  garde le sien. Remède essayé (le vecteur).
- **zeroinfl et hurdle à `model = FALSE`** (décidé par le coordinateur
  le 18.12) : le tableau échouait avant toute variance, sous `classical`
  aussi, dans `summary.zeroinfl()` (« predicted probabilities cannot be
  computed with missing newdata »), appelé par `.pscl_coefs()`, dans la
  0.14.1 comme dans la base. `summary()` seul échoue de même.
  `.pscl_refuse_no_frame()` (`R/regression_frame_pscl.R`, classe
  `spicy_unsupported`) refuse à l'entrée des deux cadres : l'ajustement
  ne garde pas son cadre, et son résumé a besoin des résidus. Remède
  essayé : `model = TRUE`, le défaut, tableau calculé.
- **multinom à `summ` non nul sous `classical`** : `summary.multinom()`
  → `multinomHess()` échoue sur « subscript out of bounds »
  (`R/regression_frame_multinom.R`, dans la 0.14.1). Confié au lot
  multinomiaux.

## 4. Variance en grappes d'un multinom pondéré

Trouvé en essayant le remède des comptes. `sandwich::estfun.multinom()`
pondère les scores par `model.weights(model.frame(x))`, et le cadre que
nnet reconstruit n'a pas de poids : les scores d'un multinom pondéré
étaient non pondérés, et `CR1` sortait faux sans message, dans la base et
dans la 0.14.1. `MASS::birthwt`, `race ~ smoke + ht`, poids de 1 à 3,
21 grappes : 0,1545 ; 0,2167 ; 0,3952 ; 0,0922 ; 0,2333 ; 0,4327 au lieu
de 0,3319 ; 0,4585 ; 0,9216 ; 0,1730 ; 0,4613 ; 0,9219 (données
dépliées). zeroinfl, hurdle et betareg pondérés, mesurés de même, sont
justes.

Décidé : un multinom à poids différents de 1 prend la forme D M D de
`.weighted_cluster_vcov()`, avec ses scores pondérés par
`.multinom_weighted_estfun()`. C'est la règle déjà écrite pour un polr à
poids de fréquence (Stata, [P] _robust, p. 23 : les copies d'une ligne
dans la grappe de la ligne). Si une version future de sandwich ou de
nnet trouve les poids dans le cadre, l'assistant ne les applique pas une
seconde fois. Un multinom sans poids ou à poids égaux à 1 garde
`vcovCL()` (test). La même pondération vaut pour un multinom à poids
nuls, qui passait déjà par D M D (poids nuls hors calcul, les autres
étaient alors pris pour 1).

Étalons : égal à `vcovCL()` sur les données dépliées pour des poids
entiers (écart 0 sur l'arbre, 1e-3 dans le test, valeurs fixées). Pour
des poids non entiers, que le dépliage ne couvre pas, égal à la forme
D M D calculée à la main dans le test (scores w_i (y_ij − p_ij) x_i
sommés par grappe, entre deux variances du modèle), sans passer par les
fonctions du package (1e-8). Pesée : un refus aurait été plus court
(10 lignes) mais aurait retiré une variance que le package affiche pour
un usage courant, et le calcul juste réutilise un assistant éprouvé
(25 lignes). Décision du coordinateur le 18.12 : le calcul est gardé.

Signalement amont prêt, non posté (sandwich 3.1-3, nnet 7.3-20) :
`estfun.multinom()` lit les poids par `model.weights(model.frame(x))`,
et `model.frame()` d'un ajustement nnet ne les garde pas. Les scores
d'un multinom pondéré ne sont donc pas pondérés : au maximum de
vraisemblance pondérée, leur somme devrait être nulle.

    bw <- MASS::birthwt
    set.seed(4)
    bw$fw <- sample(1:3, nrow(bw), TRUE)
    m <- nnet::multinom(factor(race) ~ smoke + ht, data = bw, weights = fw,
                        trace = FALSE)
    colSums(sandwich::estfun(m))
    # 2.3927 1.3868 0.1176 3.0343 1.9110 0.0733 (exécuté le 18.12)
    model.weights(model.frame(m))
    # NULL

Conséquence : `vcovCL()` d'un multinom pondéré par des poids de
fréquence s'écarte de celui des données dépliées d'un facteur 2 environ.

## 5. Avertissement de dispersion et variance HC non finie (décidés le 18.12)

- **glm quasi à poids nuls.** R émet son avertissement de dispersion à
  chaque appel de `summary.glm()`. Mesuré sur la base : `compute_model_vcov()`
  (par `vcov.glm()`), `build_b_rows()` → `.glm_wald_test()`,
  `extract_fit_stats()`, soit trois. Quatre avec une colonne AME
  (`extract_ame_glm()` → `.glm_wald_df()`). Douze pour une paire
  emboîtée (`default_nested_tokens()`, `validate_class_appropriate_tokens()`,
  `has_estimated_dispersion()`, deux fois chacun, plus trois par cadre).
  La 0.14.1 en donnait deux pour un modèle, quatre pour une paire.
  Décidé : `.glm_wald_test()` (`R/regression_extract.R`), qui ne lit que
  le nom du test, étouffe ce seul avertissement
  (`.muffle_zero_weight_dispersion()`). Les avertissements des cadres
  sont tenus par `hold_once` de `table_regression()` sous la clé
  `glm_zero_weight_dispersion` (`.is_zero_weight_dispersion()`,
  `R/abort.R`). Le texte de R est traduit : il est reconnu par
  `gettext(..., domain = "R-stats")`. Un tableau d'un modèle redonne
  l'avertissement de R, une fois. Un tableau de plusieurs modèles donne
  « Observations with zero weight are not used to calculate the
  dispersion for Model 1, Model 2. » (`.once_message()`,
  `R/regression_frame.R`, `spicy_fallback`). Test : un avertissement pour
  un tableau simple, avec AME, et pour une paire emboîtée.
- **Variance HC non finie.** `sandwich::vcovHC()` seul rend NaN pour
  chaque coefficient d'un lm ou d'un glm dont une observation a un levier
  de 1 (indicatrice d'une seule ligne), sous HC2 à HC5, avec son
  avertissement. La 0.14.1 affichait des tirets dans les colonnes SE, IC
  et p. La base retirait ces colonnes de la console et de `output =
  "data.frame"`, la note annonçant HC3. `"long"` et `broom::tidy()`
  donnaient NaN. Décidé : la branche HC de `compute_model_vcov()`
  refuse une variance dont la diagonale n'est pas finie
  (`.abort_hc_not_finite()`, `spicy_unsupported_vcov`), quel qu'en soit
  le motif. Quand des leviers valent 1, le message dit combien
  d'observations, que l'estimateur divise les résidus par une puissance
  de 1 − h, et donne les remèdes : `vcov = "HC1"` ou `"HC0"`, ou
  réajuster sans le terme qui ajuste exactement ces observations. Les
  avertissements de sandwich sont tenus pendant le calcul et rendus tels
  quels quand la variance est finie. Remèdes essayés : HC0 et HC1 égaux à
  `vcovHC()` seul (sandwich avertit encore du levier), le modèle sans
  l'indicatrice calculé sous HC3. Test du refus sur la console, `"long"`
  et `"data.frame"`, pour HC2 à HC5 et pour le glm.
  Mesuré, non étendu : `estimatr::lm_robust(se_type = "HC3")` retire
  l'observation, avertit et rend NA pour le seul coefficient qu'elle
  identifie. Le tableau l'affiche en tiret, les autres erreurs types
  étant celles du modèle sans elle. fixest n'a pas de HC3 (refus
  existant, `vcov = "hetero"` rend HC1).
