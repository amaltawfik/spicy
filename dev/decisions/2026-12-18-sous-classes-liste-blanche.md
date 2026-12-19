# ADR 2026-12-18 — Sous-classes : liste blanche pour toutes les classes mères

**Statut** : décision 2 de la liste du 18.12, approuvée par Amal. Lot
« sous-classes », branche `lot-sousclasses-1218b`, base `763ce4c8`.
Rapport : `dev/_source/2026-12-18/rapports/sousclasses.md` du dépôt
principal.

## Contexte

Une classe placée devant une classe que spicy sait tabuler recevait la
méthode de cette classe sans un mot. La liste de refus par nom de l'ADR du
2026-11-19 ne couvrait que les classes déjà rencontrées. Exemples mesurés le
18.12, tous présents dans la 0.14.1 (source de `v0.14.1` chargée par
`pkgload::load_all()`) : `lm.beta` affichait des coefficients standardisés
à côté d'erreurs types brutes, `scam` des lignes de base de spline sous le
titre « Regression », `gamlss` une erreur R brute.

## Décision

### 1. La règle

Pour tout objet, on prend ses classes dans l'ordre de la dispatch S3
(`.class2()`, qui ajoute les superclasses d'un objet S4 : `blmerMod`,
`lmerMod`, `bmerMod`, `merMod`). La première classe qui a une méthode
`as_regression_frame()` sert l'objet. Si elle est en tête, l'objet passe.
Sinon, chaque classe placée devant elle doit être dans
`.VERIFIED_SUBCLASSES`. Sinon, refus `spicy_unsupported_class`. La règle
vaut pour toutes les classes mères (`lm`, `glm`, `nls`, `lme`, `gls`,
`gam`, `coxph`, `survreg`, `polr`, lme4, glmmTMB…). Elle ne dépend que du
vecteur de classes : une méthode propre qui rappelle celle de sa mère
(`negbin` vers `glm`, `tobit` vers `survreg`) n'est pas touchée.

Les refus par nom passent d'abord et gardent leur phrase. Le contrôle est
`.unverified_subclass()` dans `R/regression_validate.R`, appelé par
`.refuse_inherited_subclass()`. Celle-ci tourne à trois endroits : dans
`table_regression()` pour chaque modèle (en tête de
`.refuse_out_of_scope_model()`, avant le contrôle GAM où `gamlss`
plantait), dans le générique `as_regression_frame()` (une ligne avant
`UseMethod()`, ce qui couvre lme4, glmmTMB et polr, dont les méthodes ne
l'appelaient pas) et dans les méthodes de cadre qui l'appelaient déjà.
`.has_as_regression_frame_method()` lit aussi `.class2()`, pour qu'une
sous-classe S4 atteigne le refus qui la nomme au lieu de « not a supported
model class ».

Texte générique :

> `maclasse` fits are not supported by `table_regression()`.
> ℹ The class `maclasse` inherits from `lm`, but spicy has not checked it: the `lm` table would describe a plain `lm` fit, which may be another model.
> ℹ If you added `maclasse` to the fit yourself, without changing the fit, remove it first: `class(fit) <- setdiff(class(fit), "maclasse")`.

Sur un objet S4, la seconde ligne est omise : `class<-` ne s'y applique
pas.

### 2. La liste blanche et sa preuve

| Classe | Vecteur | Preuve |
|---|---|---|
| `bam` | bam, gam, glm, lm | prévue par la méthode gam ; égale à `summary()$p.table` (écart 0, mgcv 1.9) |
| `brnb` | brnb, negbin, glm | `type = "ML"` seulement, les autres sont refusés par leur nom ; égale à `summary()` |
| `coxph.null` | coxph.null, coxph | prévue par la méthode coxph : refusé seul, premier modèle de `nested = TRUE` (trouvé par la mesure) |
| `coxph.penal` | coxph.penal, coxph | fragilité creuse et `ridge()` égales à `summary()` (ADR du 19.11) ; `pspline()` et fragilité non creuse refusées par leur nom |
| `dynlm` | dynlm, lm | égale à `summary()` (écart 3e-17, dynlm 0.3-6) |
| `logbin` | logbin, glm, lm | égale à `summary.logbin()` (écart 0, logbin 2.0.6) ; titre « Log-binomial regression » juste |
| `rsm` | rsm, lm | égale à `summary()` (écart 0, rsm 2.10.6), qui ajoute l'analyse canonique |
| `survreg.penal` | survreg.penal, survreg | terme `ridge()` égal à `summary()` (écart 0, survival 3.8) ; `pspline()` refusé par son nom |
| `svrepcoxph` | svrepcoxph, svycoxph, coxph | prévue par la méthode svycoxph |
| `svrepglm` | svrepglm, svyglm, glm, lm | prévue par la méthode svyglm ; égale à `summary()` |
| `tslm` | tslm, lm | égale à `summary()` (écart 7e-18, forecast) |

Mesure : les 100 fixtures de `helper-class-fixtures.R` passent la règle et
donnent leur tableau. Aucune n'a de classe non vérifiée devant sa méthode.
Les 43 fichiers de tests lancés ont relevé trois vecteurs légitimes que la
règle refusait :

- `coxph.null` : ajouté à la liste ;
- `pht` de plm, déjà refusé par son nom par `.plm_scope_refusal()` : la
  règle le laisse passer à ce refus, qui garde sa phrase ;
- la classe inventée `myglm` de `test-registry_vcov.R`, qui servait à
  montrer qu'une sous-classe hors registre garde `classical` : le test
  prend maintenant `logbin`, de la liste et hors registre.

Ajout du 19.12. La suite entière, lancée sur l'intégration, a relevé un
quatrième vecteur : `lassorq` et `scadrq` de quantreg
(`rq(method = "lasso")` et `rq(method = "scad")`), que
`.check_rq_method_supported()` refusait déjà en nommant la méthode à
changer. La règle les laisse passer à ce refus, comme `pht`. Le texte
générique les nommait par leur classe et proposait de l'ôter.

Le balayage du code de survey a trouvé `svrepcoxph`, ajoutée à la liste, et
`svyivreg`, refusée.

### 3. Les refus par nom ajoutés

Chaque refus a été rejoué sur un vrai ajustement (bibliothèque privée du
lot) et sur la 0.14.1.

| Classe | 0.14.1 | Cause dite | Remède essayé |
|---|---|---|---|
| `lm.beta` | B standardisé, SE brute, intercept « – » | `coef()` standardisé, `vcov()` brut | `standardized = "basic"` sur le `lm()` : mêmes valeurs que lm.beta (8 chiffres) |
| `lmp` (lmPerm) | p des tests t | p de permutation | `lm()` |
| `segmented` | ligne `psi1.x` à 0, p = 1 ; point de rupture absent | rupture qui n'est pas un coefficient | aucun |
| `brglm` | « Logistic regression », AIC de maximum de vraisemblance | réduction de biais | `glm(..., method = brglm2::brglmFit, type = "AS_mean")` : écart 8e-8 (logit), 5e-7 (probit) |
| `bayesglm` | « Logistic regression », « classical (Fisher information) » | mode a posteriori sous loi a priori | `glm()` ou `rstanarm::stan_glm()` |
| `gnm` | avec `Mult()`, SE affichées où `summary()` met NA | paramètres non identifiés | `glm()` sans terme non linéaire : écart 2e-6 |
| `Gam` (gam) | `s(age, 4)` en une pente linéaire | lissage par backfitting | `mgcv::gam()` |
| `scam` | neuf lignes `s(lwt).k` | lissage sous contrainte de forme | `mgcv::gam()` sans contrainte |
| `mfp` | termes nommés `lwt.1` pour `I((lwt/100)^1)` | transformée et échelle cachées | `glm(fit$formula, ...)` : écart 0 |
| `gamlss` | erreur brute « $ operator is invalid » | plusieurs prédicteurs (location, échelle, forme) | aucun |
| `blmerMod`, `bglmerMod` | refus générique « not a supported model class » | mode a posteriori sous loi a priori | `lme4::lmer()` / `glmer()`, ou `rstanarm::stan_lmer()` / `stan_glmer()` |
| `survreg.penal` avec `pspline()` | douze lignes `ps(age)k` | une base de spline, là où le modèle imprimé donne un test linéaire et un non linéaire | aucun |
| `svyivreg` (survey) | chiffres de `summary()` sous « Std. errors: Classical », sans plan | erreurs types du plan dites classiques | aucun |
| `psm` (rms) | refus existant | phrase reprise telle quelle | `survival::survreg()` |

`psm` était refusé par la méthode survreg. La règle l'aurait devancé avec
le texte générique : sa phrase passe dans `.inherited_subclass_reason()`.
Le bloc de `as_regression_frame.survreg()` n'est plus atteint que par un
appel interne direct.

### 4. Coût pour l'utilisateur qui ajoute sa propre classe

Un `lm` portant une classe ajoutée à la main est refusé, alors qu'il passait.
Le message nomme la classe et donne la ligne qui la retire. Essayé : le
tableau sort ensuite, avec une ou deux classes ajoutées. Le remède est au
conditionnel (« without changing the fit »), parce qu'il serait faux pour
`lm.beta`, dont le `coef()` change : les classes de paquet connues ont leur
propre phrase, qui ne le propose pas.

## Options pesées

- A. Liste blanche et texte générique seuls (40 lignes) : `lm.beta`
  aurait reçu un remède qui rend un tableau faux. Écartée.
- B. A plus les refus par nom de l'inventaire, limitée à `lm`, `glm`,
  `nls`, `lme`. Retenue par Amal, puis étendue.
- B étendue (retenue) : même code, la condition sur la mère retirée,
  `.class2()` pour les objets S4, une ligne dans le générique. Environ 20
  lignes de plus que B. Les refus par nom ajoutés à la demande (blme,
  `survreg.penal`, lmPerm, brglm, mfp, `svyivreg`, `psm`) font l'essentiel
  du reste.
- C. Routage d'une sous-classe inconnue vers `fallback =` : non codé,
  mesuré dans le rapport.

## Limites

- Les classes lues seulement ne sont pas dans la liste (`gsl_nls` de
  gslnls, `butchered_lm` de butcher, `stanmvreg`). Elles sont refusées par
  le texte générique.
- Une sous-classe S4 d'une classe mère n'a plus le repli `fallback =`,
  qu'elle avait comme classe sans méthode (`blmerMod` dans la 0.14.1).
- `rsm` et `dynlm` passent avec les limites de la méthode `lm` : l'AME
  d'un terme `FO()` sort sur des lignes à part, celui de `dynlm` est
  laissé vide avec un avertissement de marginaleffects.

## Garde

`tests/testthat/test-inherited_subclasses.R` : un test par refus par nom
(objets construits par `structure()` pour les paquets hors Suggests, vrais
ajustements pour survival, survey et lme4 avec des classes S4 déclarées
dans le test). Le refus d'une classe inventée est testé sur `lm`, `glm`,
`nls`, `lme`, `gls`, `gam`, `coxph`, `survreg`, `polr` et sur une
sous-classe S4 de `lmerMod`, avec le remède essayé. Le refus est aussi
testé par chaque entrée (liste, `nested = TRUE`, AME de lm et de glm,
`fallback`). Chaque classe de la liste a son étalon : égalité à
`summary()`.
