# ADR 2026-12-17 — L'effet marginal moyen sur les lignes et avec les poids du modèle

**Statut** : décidé sous délégation le 17 décembre 2026, à relire par
Amal. Un lot, un fichier de `R/` (`regression_ame.R`), un fichier de
tests nouveau (`tests/testthat/test-rows_ame_data.R`).

## Contexte

L'audit des lignes du 17.12 (`dev/_source/2026-12-17/rapports/rows_audit_{A,C}.md`)
a comparé le tableau d'un ajustement « sale » à celui du même modèle
ajusté sur les lignes propres. Quatre défauts touchaient l'AME :

1. un `rms::ols()` ou `rms::Glm()` pondéré dont des lignes manquent
   donnait l'AME non pondéré, sans message (0.14.1 comprise) ;
2. un fixest ajusté avec `subset` ou des poids nuls : la 0.14.1
   moyennait l'AME sur toutes les lignes des données (faux, sans
   message) ; le code de la 0.15 en développement le refusait avec le
   message des « données modifiées » ;
3. un `logistf()` ignore `subset` (l'argument part dans `...`), mais
   spicy le réappliquait en relisant les données, et refusait l'AME ;
4. un ivreg ou un iv_robust ajusté dans une fonction : les ddl de l'AME
   sous une variance groupée tombaient sur le minimum de tous les
   coefficients.

La règle commune : les lignes et les poids se lisent dans l'ajustement,
et aucun repli silencieux.

## Décisions

### A1. Poids de rms : le remplissage retiré quelle que soit la classe du `na.action`

`weights()` d'un ajustement rms rend un vecteur complété de `NA` aux
lignes écartées (763 valeurs, 15 `NA`, pour 748 lignes dans la
reproduction). Le `na.action` de rms est une liste de classe `"delete"`
dont `$omit` liste ces positions. `.spicy_ame_fit_wts()` ne retirait le
remplissage que pour la classe `"exclude"` : le vecteur restait non
fini et la fonction rendait `NULL`, soit des poids égaux.

Décidé : les positions du `na.action` sont retirées quelle que soit sa
classe (`$omit` d'une liste). Si `weights()` est vide (polr) ou encore
non fini, la colonne `(weights)` du cadre du modèle prend le relais.

Écart à la consigne, pesé et mesuré : la consigne mettait la colonne
`(weights)` du cadre en premier. Un balayage de 31 classes pondérées
(lm, glm, glm.nb, polr, rlm, multinom, clm, betareg, gam, lmer, glmer,
glmmTMB, feols, zeroinfl, hurdle, tobit, ivreg, lm_robust, iv_robust,
logistf, geeglm, lmrob, glmrob, coxph, lme, rq, plm…) a montré une
différence : pour un glm binomial à réponse `cbind()`, `weights()` vaut
les poids fois les essais, le cadre les poids seuls. L'AME de ces
ajustements est pondéré par les essais depuis toujours (c'est aussi la
règle de `.glmmTMB_binomial_trials()`). Avec le cadre en premier, il
aurait changé sans message. `weights()` reste donc la première source ;
le cadre sert quand `weights()` ne peut pas être aligné. Après la
correction, le balayage donne les mêmes poids qu'avant pour les 31
classes ; seuls rms ols et Glm changent. `lrm` était juste : ses
`weights()` sont vides et le cadre les donnait déjà.

### A2. Plus de poids égaux par défaut

Un ajustement dont les poids varient mais ne peuvent pas être ramenés
aux lignes du modèle (valeurs non finies restantes, ou longueur
différente des lignes sur lesquelles l'AME est moyenné) n'a pas d'AME :
colonne omise, avertissement `spicy_fallback` « its weights could not be
aligned with the rows of the model », avec une indication. Les cas
voulus de `NULL` restent : pas de poids, poids constants, `weights` de
nlme (structure de variance).

Mise en œuvre : `.spicy_ame_fit_wts()` signale la condition
`spicy_ame_wts_unaligned` ; `.ame_wts_unaligned(fit, n)` la convertit en
raison, contrôlée aux deux entrées (`extract_ame_rows()` et
`.compute_ame_rows_for_frame()`), juste après `.ame_data_check()`, avec
le même avertissement. Aucun cas réel connu ne déclenche encore
l'avertissement après A1 : il est testé sur un objet modifié et par une
liaison simulée.

### A3. fixest : les lignes de `fixest::obs()`

`insight::get_data()` rend toutes les lignes des données d'un fixest,
sans `subset` ni les lignes retirées pour `NA` ou poids nul. Décidé :
`.fixest_ame_rows()` lit les données de l'appel
(`fixest::fixest_data(sample = "original")`), garde les lignes de
`fixest::obs(fit)` et les attache par `marginaleffects::set_modeldata()`,
comme gam et plm. Les poids (`fit$weights`) sont ceux de ces lignes.

Garde : rien n'est attaché quand aucune ligne n'a été retirée (le
fixest ordinaire ne change pas), ni quand les données n'ont plus le
nombre de lignes de l'ajustement (`fit$nobs_origin`) : les données ont
changé, `.ame_data_check()` refuse alors l'AME comme avant (test
existant de `test-ame_data_check.R`, et test nouveau).

Option écartée : `fixest_data(sample = "estimation")` seul. Sondé sur
des données raccourcies de dix lignes après l'ajustement, il rend
encore 150 lignes sans erreur : il ne dit pas que les données ont
changé, d'où la garde sur `nobs_origin`.

### A4. logistf : les lignes du cadre du modèle

`.logistf_ame_rows()` lit les données de l'appel dans l'environnement
de la formule et garde les lignes nommées par le cadre du modèle
stocké (`fit$model`), sans réappliquer `subset`. Sans cadre stocké, ou
si les données ont perdu ces lignes, rien n'est attaché et le contrôle
des données refuse l'AME. flic et flac suivent la même voie quand leur
appel a des données. Pas d'avertissement sur le `subset` ignoré : idée
laissée à Amal.

### A5. Correspondance coefficients-termes lue dans l'ajustement

`.ame_rows_min_df()` lit l'attribut `assign` de
`stats::model.matrix(fit)` avant tout recours à insight. AER::ivreg,
iv_robust et lm_robust le donnent sans relire les données d'un appel
fait dans une fonction (vérifié). La matrice n'est gardée que si ses
colonnes nomment tous les coefficients testés ; sinon insight, puis la
règle prudente (tous les coefficients), qui reste juste.

Le package `ivreg` (autre source de la classe) n'est pas installé chez
Amal ni dans les Suggests : non testé.

Constat en passant : un iv_robust ajusté dans une fonction qui passe
`clusters` par `...` n'a pas d'AME (marginaleffects ne retrouve pas ses
données). L'avertissement le dit ; rien de faux n'est imprimé.

### A6. Les lignes de poids nul ne sont pas des observations du modèle

Ajouté au lot le 17.12 au soir, après la sonde des poids nuls
(`dev/_source/2026-12-17/rapports/rows_audit_Z.md`, écarts 3 et 14).

Constat : un `ordinal::clm()` à poids nuls garde 181 valeurs ajustées
pour 189 lignes de cadre ; `.ame_data_check()` refusait l'AME avec le
message des « données modifiées ». La 0.14.1 la calculait, égale à
celle du modèle réajusté sans ces lignes : régression du cycle.

Décidé, en deux gestes :

- `.ame_data_check()` admet un ajustement dont les prédictions omettent
  exactement ses lignes de poids nul (`.ame_positive_rows()`) et
  compare les prédictions sur les lignes de poids positif. Des données
  raccourcies après l'ajustement restent refusées.
- Les données de l'AME sont les lignes de poids positif
  (`.ame_positive_data()`), avec leurs poids (`.ame_wts_on()`), dans
  les deux voies qui appellent marginaleffects (lm/glm et cadre). La
  réduction se fait après le contrôle des prédictions (rms, enquêtes),
  qui apparie les valeurs ajustées à toutes les lignes.

Les mêmes lignes sont attachées au modèle par
`marginaleffects::set_modeldata()` : marginaleffects règle le pas de sa
dérivée numérique sur les données du modèle et non sur `newdata`.

Option écartée : garder les lignes de poids nul dans les données avec
un poids 0. L'estimation est la même, mais l'erreur type d'une pente
différait du modèle réajusté de 2e-5 à 5,9e-4 en relatif (lmrob,
betareg, polr, clm, ivreg), et `avg_slopes()` appelé seul donne le même
écart. Avec les lignes retirées et attachées, ces cinq classes donnent
le tableau du modèle réajusté sur les données du test (écart 0,
mesuré).

Reste un écart d'amont pour lm_robust, iv_robust et logistf : avec les
mêmes coefficients, la même variance, les mêmes données attachées et le
même `newdata`, `avg_slopes()` appelé seul rend des erreurs types de
pente distantes de 5,6e-5, 3,1e-4 et 2e-5 (relatif). Cause non isolée,
dans la dérivée numérique de marginaleffects. Le test garde pour ces
trois classes une tolérance de 1e-3 sur l'erreur type, l'IC et p,
commentée. Les estimations et les lignes par écart type sont exactes.
La voie A (Satterthwaite, contraste exact) garde toutes les lignes avec
leurs poids : un poids nul n'y pèse rien et rien n'y est numérique.

Rejeu indépendant du 17.12 au soir, sur d'autres données (Prestige,
9 poids nuls ; scripts et sorties dans
`dev/_source/2026-12-17/sondes/mesures_relecture/amed/`) : les
estimations sont égales partout. L'erreur type d'une pente garde la
précision de la dérivée numérique d'amont. Écarts relatifs mesurés
entre l'ajustement à poids nuls et le modèle réajusté : lmrob 1,4e-5 et
5,2e-5 (le code d'avant donne les mêmes valeurs, et l'écart paraît
aussi sous `subset` seul), lm_robust 1,8e-4 et 4,1e-4, iv_robust 6,4e-4
(1,2e-3 sur une borne de l'IC), logistf 5,5e-5. `avg_slopes()` appelé
seul sur les deux ajustements rend chaque fois le même écart, alors que
les coefficients coïncident à 5e-10 et les variances à 5e-9 ou mieux.
L'égalité exacte des cinq classes ci-dessus vaut donc pour les données
du test, pas en général.

### A7. `ame_type = "sd"` : l'écart type sur les lignes de poids positif

`.ame_gap_size()` prenait l'écart type de la variable sur toutes les
lignes des données de l'AME : 3,1268 au lieu de 2,9823 pour l'AME de
`age` d'un lm à 8 poids nuls sur 189 lignes. Il prend maintenant les
poids des mêmes lignes (`w`) et calcule l'écart type sur celles de
poids positif, aux trois endroits qui l'appellent (`avg_comparisons()`
par `.ame_gap()`, le contraste de la voie A, l'AME ordinal à offset).
L'écart type reste non pondéré, comme le dit la documentation de
`ame_type`. Fonctionnalité nouvelle du cycle : pas de NEWS.

Étalons : un balayage paramétré de 14 classes du registre de l'AME qui
acceptent des poids nuls et donnent les mêmes coefficients avec et sans
ces lignes (lm, glm quasi-binomial et Poisson, glm.nb, rlm en
`wt.method = "case"`, lmrob, betareg, polr, clm, feols, ivreg,
lm_robust, iv_robust, logistf) : tableau de l'AME (estimation, erreur
type, ddl, IC, p), par pente et par écart type, égal à celui du modèle
réajusté. Plus la valeur à la main 2,9823175 = pente moyenne × sd(age)
sur les 181 lignes, et les trois AME de clm (−0,00259176, −0,00026734,
0,00285910) du modèle réajusté.

Classes non balayées, parce que leurs coefficients changent avec des
poids nuls (amont) ou qu'elles les refusent : rlm en `inv.var`, gam,
lmer, plm within, geeglm échangeable, selection, glmrob, tobit, mmrm.

## Étalons

Tous dans `tests/testthat/test-rows_ame_data.R` :

- rms ols pondéré sous `subset` et `NA` : tableau égal au modèle sur
  les lignes propres (1e-8) ; AME(age) = b_age + b_age:lwt × moyenne
  pondérée de lwt, calculé à la main.
- rms Glm poisson, poids nuls compris : égalité (1e-7) et moyenne
  pondérée de exp(eta)(b_age + b_age:lwt × lwt) à la main.
- fixest : feols sous `subset`, égal au modèle filtré ; 17,47677 =
  b_age + b_age:lwt × moyenne de lwt, qui est aussi la valeur de
  `marginaleffects::avg_slopes()` sur les lignes filtrées. feols, feols
  à effets fixes, feglm logit et fepois pondérés avec `subset`, `NA` et
  poids nuls : égaux au modèle sur les lignes propres (1e-7).
- logistf sous `subset` ignoré : égal au modèle sans `subset` ;
  −0,007816361 = moyenne de p(1 − p)(b_age + b_age:lwt × lwt), à la main.
- ivreg (AER) en CR2 et lm_robust, iv_robust avec et sans `clusters`,
  ajustés dans une fonction : égaux au niveau global ; ddl de chaque
  AME = minimum des ddl des coefficients qui portent sa variable.

Contre-épreuve : avec le `regression_ame.R` d'avant, ces tests échouent
(rms, fixest, logistf, ivreg, lm_robust).
