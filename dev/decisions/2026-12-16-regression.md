# ADR 2026-12-16 — Lot régression : AME d'un prédicteur à seuil, non-convergence, sigma, glance(), polr pondéré, interactions de rms et fixest

**Statut** : décidé sous délégation le 2026-12-16, sur la liste validée
par Amal le 15.12 (points 13, 16, 17, 18, 23, 24 et 25, plus les
libellés d'interaction). Un point s'écarte de la lettre de la liste
(17, code 9) et attend son accord.

## Décisions

### 16. Plus de ligne AME vide pour un prédicteur entré seulement par un seuil

Un prédicteur dont chaque terme le prend par un seuil (`cut(x, 3)`,
`I(x <= 5)`, `x > 5`, `findInterval()`, `ifelse(x > 5, x, 0)`) n'a pas
de ligne à lui : ses coefficients sont ceux des classes. Sa ligne AME,
ajoutée sous les coefficients, ne portait que des tirets. Elle est
retirée, sans avertissement ni phrase de note. Un prédicteur qui entre
aussi autrement (`x + I(x <= 5)`, `log(x) + I(x > 5)`) garde sa ligne,
vide, avec l'avertissement et la phrase de la note.

Deux défauts trouvés en vérifiant, corrigés dans le même mouvement :

- `cut(x, 3)` recalcule ses bornes sur les données où on l'évalue. Le
  test numérique de saut échouait (`predictions()` refuse des niveaux
  nouveaux) et l'AME sortait à 0,00 (`lm(mpg ~ cut(hp, 3) + wt)`, ligne
  `hp`, vérifié en exécutant). Règle ajoutée : un terme constant par
  morceaux en x (un appel de `cut`, `findInterval`, des comparaisons,
  des opérateurs logiques, `floor`, `ceiling`, `round`, `trunc`,
  `sign` autour de chaque occurrence) fait sauter la prédiction ; si le
  test numérique échoue, la formule décide. S'il réussit et ne trouve
  pas de saut (seuil hors des données), l'AME reste.
- Sur la route lm, la ligne AME d'un terme transformé porte le nom du
  terme (`log(hp)`), et le garde-fou cherchait `hp` : `log(hp) +
  I(hp > 120)` gardait son AME. Les lignes sont maintenant rapportées à
  leur variable.

Limite laissée : sur certaines données, `cut(x, 3)` fait échouer
`avg_slopes()` lui-même (« Unable to compute predicted values ») et
toute la colonne AME reste vide, avec l'avertissement existant. Le
défaut est en amont du garde-fou et préexistait ; les bornes fixes
(`cut(x, c(-1, 5, 11))`) n'ont pas ce problème.

Options pesées : retirer toute ligne AME vide au rendu (plus large, mais
efface aussi les lignes vides d'autres causes, que rien n'explique
alors) ; décider sur la seule formule (faux pour `sin(x)` ou
`ifelse(x > 5, x, 5)`, continus). Taille : environ 90 lignes dans
`R/regression_ame.R`.

### 13. Statistiques d'ajustement d'un modèle non convergé

Elles étaient déjà gardées pour toutes les classes sauf glmmTMB, qui
blanchit les R² et l'ICC (décision 37). Reste la phrase : quand le
tableau montre une statistique autre qu'un effectif pour un modèle non
convergé, la note ajoute « The fit statistics are computed at that
stopping point too. » / « Les statistiques d'ajustement sont elles
aussi calculées à ce point d'arrêt. ». Pas de phrase sous
`show_fit_stats = "nobs"` ni pour un glmmTMB dont les statistiques
dérivées sont vides. Taille : 20 lignes et deux clés.

### 17. Codes 9 et 10 de nlminb

Lu dans la source de R 4.6.2 (`stats:::port_msg`, affiché en
exécutant) : `` `9` = "function evaluation limit reached without
convergence (9)" `` et `` `10` = "iteration limit reached without
convergence (10)" ``. `nlminb()` met `convergence = 1` pour tout code
hors de 3 à 6 et le message dans `message`. Le 10 est la limite
d'itérations (`iter.max`), le 9 celle des évaluations de la fonction
(`eval.max`) : ce n'est pas la même chose, et le remède diffère.

Décidé : 10 donne « iteration limit reached » / « limite d'itérations
atteinte » (clé existante) ; 9 donne une clé nouvelle, « function
evaluation limit reached » / « limite d'évaluations de la fonction
atteinte ». Tout autre message passe tel quel. **À confirmer par
Amal** : sa liste disait « limite d'itérations » pour les deux. La
fixture plafonnée des tests (`iter.max = 1, eval.max = 1`) s'arrête sur
le code 9.

### 18. Le remède de chaque classe dans l'avertissement

Une ligne « i » de plus dans `spicy_nonconvergence`, une phrase par
classe, anglaise comme le reste de l'avertissement. Noms d'arguments
lus dans les `formals()` et l'aide des versions installées
(2026-12-16) : `glm.control(maxit)` (stats 4.6.2), `maxit` de
`MASS:::rlm.default` (7.3.66) et de `nnet.default` (7.3.21),
`control = list(maxit)` passé à `optim()` pour polr (aide : « ...:
additional arguments to be passed to optim, most often a control
argument »), svyolr et flexsurvreg (aide : « Optional arguments to the
general-purpose optimisation routine optim »), `clm.control(maxIter)`,
`clmm.control()` dont `...` va à l'optimiseur (`iter.max`, `eval.max`
de nlminb), `lmerControl()` et `glmerControl()` (`optimizer`,
`optCtrl`, lme4 2.1.0, avec `?lme4::convergence`),
`glmmTMBControl(optCtrl, optimizer)` (1.1.15.2), `glm.iter` et
`fixef.iter` (fixest 0.14.2), `zeroinfl.control(maxit)`,
`hurdle.control(maxit)` (pscl 1.5.9), `betareg.control(maxit)` (3.2.6),
`geese.control(maxit)` (1.3.13), `gam.control(maxit)` (mgcv 1.9.5),
`logistf.control(maxit)` (1.26.1), `coxph.control(iter.max)` (3.8.13),
`nls.control(maxiter)`, `iterlim` pour mlogit et selection (passé par
`...` à l'optimiseur ; les fits plafonnés des tests l'emploient). Les
classes sans verdict lu n'ont pas de phrase. Un test vérifie ces noms
dans les `formals()` installés.

### 23. Jeton `sigma` pour lm_robust, iv_robust et ivreg

Proposition 3 de `dev/decisions/2026-12-05-estimatr-2.1.0.md`, mise en
œuvre. La valeur est calculée par spicy, jamais lue par `sigma()` (dont
la méthode n'existe que depuis estimatr 2.1.0) : `sqrt(res_var)` pour
estimatr ; pour un ajustement `se_type = "none"`, qui ne garde pas
`res_var`, `sqrt(RSS / df.residual)` sur ses résidus s'il n'est pas
pondéré, `NA` sinon ; `fit$sigma` pour `ivreg` (AER et ivreg le
stockent). Étalons dans le test : `sigma(lm())` pour lm_robust (simple,
pondéré, par grappes, à effets fixes, `se_type = "none"`), `ivreg$sigma`
et `summary(ivreg)$sigma` (2,728, imprimé par `summary()`) pour
iv_robust et ivreg, pondérés compris. Le registre offre le jeton pour
les trois classes ; l'aide générée le dit. Le paquet ivreg n'est pas
installé : seul AER a été exécuté.

### 24. `glance()` rend toutes les statistiques du tableau

23 colonnes ajoutées après celles de la 0.14.1, dans l'ordre du
vocabulaire de `show_fit_stats`, avec le nom de broom quand broom a la
même statistique : `nevent` (`glance.coxph()`), `within.r.squared`
(`glance.fixest()`), `max.cluster.size` (`glance.geeglm()`). broom
appelle `pseudo.r.squared` le R² de McFadden pour fixest et celui de
Ferrari pour betareg : chaque pseudo-R² a ici sa colonne, suffixée du
nom de son auteur. S'y ajoutent une colonne `n.groups.<facteur>` par
facteur de groupement (la ligne « Groups » du tableau, une par facteur)
et, sous `nested = TRUE` seulement, les statistiques de changement
(`F.change`, `p.value.change`, `r.squared.change`, `chisq.change`…).
Le bloc « Fixed effects » (oui/non) n'est pas une statistique et reste
hors de `glance()`. Noms de broom 1.0.13 lus en exécutant ses
`glance()` sur coxph, fixest, betareg, geeglm, glm.nb, polr, svyglm,
lm_robust et lmer.

Option écartée pour `n_groups` : une colonne liste (illisible par les
outils qui lisent `glance()`).

### 25. polr à poids de fréquence et variance par grappes

Lu dans les manuels de Stata 19 (PDF publics téléchargés le
2026-12-16) :

- [R] ologit, p. 2 (`rologit.pdf`) : « fweights, iweights, and pweights
  are allowed », et `vce(cluster clustvar)` figure parmi les options,
  sans restriction sur les poids.
- [P] _robust, Methods and formulas, p. 23 (`p_robust.pdf`) : « If the
  weights are fweights, the formulas below do not apply; fweights are
  treated in such a way to give the same results as unweighted
  observations duplicated the appropriate number of times. » Pour les
  estimateurs du maximum de vraisemblance, p. 23-24 : V = D M D, M =
  n_h/(n_h - 1) fois la somme des produits des sommes de scores par
  grappe (k = 1 : pas de facteur (n - 1)/(n - k)).

Stata calcule donc la variance par grappes d'un ologit à poids de
fréquence, comme sur les données développées. spicy l'offre au lieu de
la refuser : V = D M D avec D la variance du modèle (inverse de la
hessienne pondérée, celle des données développées) et M = G/(G - 1)
fois le produit croisé des sommes par grappe des scores pondérés
(`sandwich::estfun()`), soit le CR1 que spicy calcule déjà pour polr.
Étalon du test : `sandwich::vcovCL()` sur les données de
`MASS::housing` développées (1 681 lignes, chaque copie dans la grappe
de sa ligne), écart relatif 4e-6, dû à l'arrêt de l'optimiseur des deux
ajustements. Pour des poids qui somment au nombre de lignes, la formule
rend `vcovCL()` à 6e-14 près, et `vcovCL()` reste appelé. Un vecteur
`cluster` d'une valeur par unité de poids (longueur 1 681) est refusé
par le contrôle de longueur : les grappes vont par ligne. Aucun appel à
Stata dans les tests.

Taille : la fonction de refus (35 lignes) devient le calcul (25
lignes) ; une ligne dans `.expected_cluster_length()`.

### Libellés d'interaction : spline de rms et i() de fixest

Le libellé donné à `rcs(x, 3):sex` (rms) ou à `x1:i(sex)`,
`i(sex):x1`, `i(g, x1)` (fixest) ne trouvait aucune ligne et avertissait
« matches nothing ». La décomposition des lignes d'interaction
(`.reg_interaction_parts()`) lit maintenant les colonnes que ces
moteurs nomment eux-mêmes : « x1 », « x1' » pour un spline de rms
(`.rms_expanded_rows()`), « sex::f » pour un i() de fixest
(`model_matrix_info`), et les pentes par niveau d'un `i(f, x)`. Ces
interactions se rangent alors comme celles de lm : un en-tête
(« rcs(x1, 3) × sex », ou le libellé donné) et une ligne par
coefficient (« x1 × m », « x1' × m »). Changement d'affichage par
défaut pour ces deux familles, qui montraient les noms du moteur
(« x1:sexm », « g::a:x1 ») ; les sorties machine gardent ces noms.
Reste comme le moteur le nomme : `i(f, i.z)` (fixest ne garde pas les
niveaux du second facteur dans `model_matrix_info`).

Taille : 95 lignes dans `R/regression_interactions.R`.

## Vérification

Voir le rapport `dev/_source/2026-12-16/rapports/regression.md` du
dépôt principal.
