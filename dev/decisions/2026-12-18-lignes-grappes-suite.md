# ADR 2026-12-18 — Grappes, suite : colonne relue dans des données réordonnées, mlogit, lme

**Statut** : décidé sous délégation le 18 décembre 2026 (lot « grappes,
suite »), à relire par Amal. Suite de
`2026-12-17-lignes-grappes-poids-nuls.md` et de
`2026-12-17-lignes-poids-nuls-r2-mlogit.md`.

## Contexte

Le rejeu indépendant du 17.12
(`dev/_source/2026-12-17/sondes/mesures_relecture/clus/rapport.md`) a
laissé cinq points. Le plus grave : `cluster = "state"` ou `~state` relit
la colonne dans les données de l'appel, et des données triées après
l'ajustement sont lues par position, donc sur d'autres lignes, sans
message. Rejoué le 18.12 sur l'arbre du lot et sur la 0.14.1 (lm sur
`AER::Fatalities`, CR1) : erreurs types 0,0946 / 0,0746 / 0,0098 au lieu
de 0,1527 / 0,1137 / 0,0177, dans les deux arbres, que les noms de
lignes aient été gardés ou refaits.

## Décisions

### 1. Les lignes relues sont celles de l'ajustement, ou la colonne est refusée

Dans `cluster_lookup_data()` (`R/abort.R`), quand la colonne n'est pas
dans le cadre du modèle et se lit dans les données de l'appel :

- **Lecture par les noms, toujours.** Les lignes se prenaient par leurs
  noms seulement quand les données avaient plus de lignes que
  l'ajustement. Elles se prennent maintenant par leurs noms aussi à
  nombre égal : des données triées dont les noms sont gardés (`d[order(),
  ]`, `dplyr::arrange()` sur un data frame) rendent les lignes de
  l'ajustement, et le tableau est juste (égal à 1e-15). Les noms entiers
  se comparent comme des entiers (`.cluster_frame_rows()`) : en chaînes,
  la seule correspondance coûtait 0,15 à 0,35 s sur 200 000 lignes.
- **Un `subset` qui répète des lignes** nomme les copies par
  `make.unique()` (« 12.1 »). Un nom absent des données est recherché sans
  ce suffixe (`.cluster_rows_by_name()`). Ce cas était refusé à tort
  (« the data have changed since the model was fitted »). Il est égal
  au modèle réajusté sur les lignes répétées.
- **Contrôle des valeurs** (`.cluster_rows_mismatch()`). Les variables
  du cadre du modèle sont réévaluées dans les données de l'appel, comme
  `model.frame()` les a évaluées pour l'ajustement (sur toutes les
  lignes, celles de l'ajustement prises ensuite), puis comparées au
  cadre gardé. Un terme transformé se compare donc comme les autres :
  `log(x)`, `factor(x)` et `poly(x, 2)` ou `scale(x)` par les
  `predvars` du cadre. `log(wage) ~ log(exper) + factor(region)` n'a
  aucune colonne du nom d'une colonne des données, et la comparaison
  par les noms seuls le laissait sans contrôle. Quand les variables ne
  s'évaluent pas (une colonne du modèle retirée des données), ce sont
  les colonnes que le cadre et les données partagent par le nom qui sont
  comparées. Un facteur se compare à un caractère par ses valeurs, un
  facteur renivelé après l'ajustement garde les siennes (même règle que
  `nested_data_mismatch()`). Les nombres se comparent à 1e-6 de la plus
  grande valeur (`.same_numbers()`) : `all.equal()` passe à l'écart
  absolu sous sa tolérance et laissait passer une variable de petites
  valeurs lue sur d'autres lignes. Le cadre comparé est celui que
  l'ajustement a gardé (`$model`, `$frame` de glmmTMB, le cadre d'un
  merMod).
- **Ajustement sans cadre gardé** (`.cluster_response_mismatch()` :
  multinom par défaut, coxph, survreg, un ajustement à `model = FALSE`).
  `model.frame()` y est reconstruit sur les données d'aujourd'hui et se
  comparerait à lui-même. On compare la réponse que l'ajustement garde à
  celle du cadre reconstruit : `$y` (glm, coxph, survreg, rms avec
  `y = TRUE`), les parts des catégories d'un multinom (`$residuals +
  $fitted.values`), `$fitted.values + $residuals` d'un lm. Un glm garde
  sa réponse dans la convention de sa famille
  (`.glm_response_as_kept()`) : un facteur vaut 0 sur son premier
  niveau, une matrice de comptes vaut la part de sa première colonne, et
  la famille binomiale écrit 0 sur les lignes de poids nul, que la
  comparaison laisse de côté.
- **Rien à comparer : refus.** Un ajustement qui ne garde ni son cadre
  ni sa réponse (`glm(model = FALSE, y = FALSE)`, `coxph(y = FALSE)`)
  ne permet aucun contrôle, et des données triées y donnaient des
  erreurs types fausses sans message. La colonne lue par son nom est
  refusée (`spicy_invalid_input`), avec deux remèdes essayés : soit réajuster
  en gardant le cadre ou la réponse, soit donner le vecteur. Avec leurs
  réglages par défaut, toutes les classes qui admettent une variance en
  grappes gardent l'un ou l'autre. Dans la sonde de 131 ajustements sur
  données intactes, trois cas reçoivent ce refus, tous à réglage non par
  défaut : les deux ci-dessus et `polr(model = FALSE)`, dont la variance
  échouait déjà par une cause brute de sandwich.
- **Cadre impossible à reconstruire.** Un cph de rms qui a écarté des
  lignes n'a pas de cadre (`model.frame()` y échoue) et ses lignes se
  lisent par les noms de sa matrice de plan. Des données triées puis
  renommées y donnaient les grappes d'autres lignes, sans message. La
  réponse que l'ajustement garde (`y = TRUE`, que `rms::robcov()` exige de
  toute façon) est comparée à la réponse évaluée sur les lignes lues
  (`.response_frame()`). Un ajustement rms sans `y = TRUE` est laissé au
  contrôle de sa variance, qui demande les deux matrices.
- **Refus sur la longueur : la cause vraie.** Un ajustement qui
  n'enregistre aucune ligne (`polr` ou `clm` à `model = FALSE`, cph sans
  matrice de plan) et qui a écarté des lignes ne permet pas de les
  retrouver dans les données. Le refus sur la longueur
  (`.check_read_cluster_length()`) accusait alors les données (« they
  have changed since the model was fitted ») alors qu'elles étaient
  intactes. Il dit maintenant que l'ajustement ne garde pas son cadre et
  donne le remède de la classe : `model = TRUE` ou `x = TRUE, y = TRUE`
  pour rms.
- **Refus** (`.abort_cluster_rows_changed()`, classe
  `spicy_invalid_input`) : la colonne lue dans les données du modèle,
  des lignes qui ne sont pas celles de l'ajustement, la première variable
  qui diffère et deux remèdes essayés : soit réajuster sur les données
  actuelles, soit donner `cluster` en vecteur d'une valeur par ligne de
  l'ajustement, dans l'ordre des données d'ajustement. Les deux rendent
  le tableau de référence (test).

Options pesées :

1. Retenu : contrôle des valeurs, plus lecture par les noms à nombre
   égal. Environ 120 lignes de `R/abort.R` commentaires compris. Coût du
   seul contrôle sur 200 000 lignes : 0,02 à 0,05 s selon la charge de
   la machine. `resolve_cluster()` entier sur des données intactes :
   0,04 s contre 0,001 s avant ; avec `subset` et `NA`, 0,39 à 0,50 s
   contre 0,52 à 0,67 s avant (la correspondance entière compense).
2. Refuser toute lecture par position à nombre égal : refuserait le cas
   courant des données intactes aux noms automatiques.
3. Comparer le prédicteur linéaire comme `.estimand_check_rows()` :
   demande un `predict()` par classe (le lot estimands n'en traite que
   deux). La comparaison des colonnes du cadre vaut pour toutes les
   classes qui gardent leur cadre, sans prédiction.

Rejoué (`p_cases.R` du lot) : refus pour lm (nom, formule, `subset` +
`NA`, poids nuls), tibble trié par `dplyr::arrange()`, glm, ivreg, polr,
clm, multinom, glmmTMB, betareg ; égal à la référence pour les cas
justes (`subset`, `NA`, `na.exclude`, poids nuls, données locales à une
fonction, tibble, facteur renivelé hors du modèle et dans le modèle,
colonne caractère, noms non numériques, noms gardés après tri, `subset`
à répétitions). lme et gls lisent leurs lignes par `.nlme_get_data()`,
qui les contrôle déjà (copie gardée par `keep.data`, sinon réponse et
partie fixe) : un lme sur données triées après l'ajustement est égal à
la référence. lmer : une colonne hors du modèle n'est pas cherchée dans
les données (`fit$call` d'un objet S4 échoue, voir « Vu en passant »).
Une colonne du modèle se lit dans le cadre gardé, juste par
construction.

Limites, écrites et non corrigées :

- Une colonne de grappe remplacée après l'ajustement n'est pas
  détectable : elle n'est pas dans le cadre du modèle.
- Une permutation qui n'échange que des lignes de mêmes valeurs sur
  toutes les variables comparées passe le contrôle.
- Des lignes retirées après l'ajustement sont refusées par la longueur
  (`.check_read_cluster_length()`), comme avant.

### 2. mlogit : la grappe donnée par son nom, une valeur par situation de choix

Les données d'un mlogit sont longues (une ligne par situation et par
option), ses scores comptent une ligne par situation : `cluster = ~g`
rendait 4728 valeurs pour 1182 situations (`mlogit::Fishing`) et l'appel
était refusé sur la longueur, dans la 0.14.1 comme dans la base.

`.mlogit_cluster_per_situation()` (`R/regression_frame_mlogit_betareg.R`) :
les lignes des données se retrouvent par leur index (situation, option)
et non par position, les variables du modèle sont comparées sur elles
comme au point 1, la colonne doit être constante dans chaque situation
(sinon refus `spicy_invalid_input` qui le dit, avec le nombre de
situations), puis elle est ramenée à une valeur par situation, dans
l'ordre des situations de l'ajustement. Des données longues réordonnées
après l'ajustement rendent donc le bon tableau. Un mlogit ajusté sur
des données larges (`shape = "wide"` dans l'appel) lit une ligne par
situation : la réponse (option choisie par situation) est comparée à
celle de l'ajustement (`.mlogit_check_wide_rows()`).
`cluster = ~g + h` construit l'interaction colonne par colonne : `[` sur
des données dfidx garde la colonne d'index, et `interaction()` échouait.

L'index d'un panel (`dfidx(idx = list(c("choiceid", "id")))`) a trois
colonnes : la situation, l'individu, l'option. L'option est la première
colonne de la seconde dimension de l'index (attribut `ids`), pas la
deuxième colonne. Lue comme telle, elle faisait refuser à tort toute
colonne des données d'un panel (« The values of `choice` on these rows
are not those of the fit »). Les colonnes de l'index se lisent par leur
nom à côté des autres (`.mlogit_with_index()`) : `cluster = ~id` nomme
l'individu, la grappe ordinaire d'un mlogit de panel, que dfidx range
dans l'index et que la recherche refusait comme « unknown variable ».

Limite : des données longues passées à `mlogit()` en data frame ordinaire
avec `idx = ` n'ont pas de colonne d'index. La colonne lue par son nom
est alors refusée sur sa longueur, avec le remède du vecteur par
situation, comme avant.

Étalon : le tableau sous `cluster = ~g` et `"g"` égale celui du vecteur
par situation (écart 0) et `sandwich::vcovCL(type = "HC0", cadjust =
TRUE)` appelé seul sur ce vecteur : 0,104133269060 ; 0,132888804842 ;
0,119174767606 ; 0,002346125875 ; 0,115143583011. Pour le panel
(`mlogit::Train`, 2929 situations, 235 individus) : `~id`, `"id"` et le
vecteur par situation donnent le même tableau, égal à `vcovCL()` seul.

### 3. mlogit pondéré

- **Poids nuls : un seul refus.** Mesuré sur l'arbre de base : le refus
  du cadre (`.refuse_mlogit_zero_weights()`, `spicy_unsupported`) ne
  sortait que pour `classical`. CR1 sortait par
  `.refuse_zero_weights_robust()` (`spicy_unsupported_vcov`), HC0, HC1,
  HC3, CR0, CR2, bootstrap et jackknife par le refus de type de la
  classe. Le refus du cadre est appelé en tête de la boucle par modèle de
  `validate_vcov_arg()` : il sort pour toute variance, puisque c'est
  l'ajustement qui n'est pas pris en charge. Le test de
  `test-rows_cluster_zero_weights.R` (vers la ligne 568) attend
  maintenant ce refus. La ligne mlogit de `.refuse_zero_weights_robust()`
  reste, en défense pour un appel direct au calcul.
- **`weights_kind`** : un mlogit à poids qui varient affiche `"case"`,
  comme `.weights_kind_from_fit()` pour un lm. Des poids constants
  restent `"none"` (mlogit les divise par leur moyenne, l'ajustement est
  celui sans poids). Le champ n'apparaît dans aucun texte du tableau d'un
  mlogit : la note dit déjà « Weights: w ».
- **Erreurs types d'un mlogit pondéré**, mesurées et non changées
  (`Fishing`, poids 1 à 3, Σw / N = 2, contre le même modèle sur les
  situations répétées w fois) : coefficients égaux à 4e-7, logLik dans le
  rapport exact 2, erreurs types plus grandes d'un facteur 1,398 à 1,434
  (√2 = 1,414). C'est la normalisation des poids par mlogit (somme
  ramenée à N) et son hessien non pondéré : à Amal et pour un
  signalement amont.

### 4. lme et gls

- **lme avec `subset` et `NA`, CR1 ou CR2.** Exécuté :
  `clubSandwich::vcovCR()` seul échoue sur cet ajustement (« all
  arguments must have the same length »). Il passe avec `subset` seul
  et avec les `NA` seuls. Le refus disait la vraie cause mais proposait
  `vcov = "classical"` ou un autre estimateur. `.abort_vcov_failed()`
  prend un remède facultatif. Pour un lme qui a un `subset` et un
  `na.action` non vide (`.lme_subset_na_remedy()`), il dit de réajuster
  sur les lignes utilisées, sans `subset`. Essayé : le réajustement a les
  mêmes coefficients et ses erreurs types CR2 égalent
  `clubSandwich::vcovCR()` seul (0,9732373384 ; 0,0896059692).
- **Vecteur d'une valeur par ligne des données, lme ou gls qui a perdu
  des lignes pour `NA` seulement.** Non reproduit sur l'arbre : le lme
  l'accepte et rend le tableau de `cluster = ~Subject` (déjà corrigé par
  le lot nlme du 17.12). Aucun changement. gls n'admet aucune variance
  CR (registre) : sans objet. Dans la 0.14.1 les deux formes étaient
  refusées pour leur longueur.

### 5. ivreg ajusté dans une fonction

Rejoué : un ivreg ajusté dans une fonction, formule écrite dans la
fonction, accepte `cluster = ~st` et `"st"` (égal à la référence). Le
défaut du rejeu venait d'une formule construite hors de la fonction :
l'environnement de la formule est alors l'environnement global, les
données locales sont parties avec l'appel et aucune classe ne peut les
retrouver (lm, polr, clm, rms le refusent de même). Rien ne les rend à
la lecture commune. Le refus « unknown variable(s) » le dit maintenant
(`.cluster_data_unfound_hint()`) : les données nommées dans l'appel ne se
trouvent pas depuis l'environnement de la formule. Il propose de construire la
formule dans la fonction ou de donner un vecteur. Les deux remèdes sont
essayés (test).

### 6. coxph avec `tt()` : la variance en grappes est refusée avec sa cause

Vu en rejouant le point 1. Un coxph à termes `tt()` déplie ses lignes,
une par sujet à risque à chaque date d'événement (15 864 lignes pour les
227 sujets de `survival::lung`), et `residuals.coxph(type = "dfbeta")`
s'arrête sur « subscript out of bounds » (survival 3.8-13). La base et la
0.14.1 rendaient cette erreur telle quelle sous `vcov = "CR0"`, que la
grappe soit donnée par son nom ou en vecteur.
`.coxph_refuse_tt_cluster()` (`R/vcov.R`, appelé dans
`validate_vcov_arg()` avant la lecture de la grappe) refuse toute
variance `CR*` d'un tel ajustement (`spicy_unsupported_vcov`), dit la
cause et donne le remède : ajuster avec `cluster = ` dans `coxph()`.
Essayé : le tableau rend alors la variance robuste de l'ajustement
(0,007324 ; 0,025577, égale à `sqrt(diag(fit$var))`), sous l'étiquette
Lin-Wei.

Pesée : la cellule `coxph` du registre reste « classical, CR0 ». Y
inscrire la condition demandait de régénérer trois pages d'aide et un
cliché pour un cas rare, et le refus tient à un résidu que survival ne
calcule pas, comme celui du lme au point 4, qui n'est pas au registre
non plus.

## Étalons

Fichier `tests/testthat/test-rows_cluster_data.R` :

- Refus sur données triées et renumérotées (classe, trois phrases du
  texte), lm par nom et formule, tibble `dplyr::arrange()`, `subset` +
  `NA`, poids nuls. Même refus pour glm, ivreg, polr, clm, multinom,
  glmmTMB, betareg, et leur tableau inchangé sur les données remises.
- Deux remèdes égaux à la référence, et la référence égale à
  `clubSandwich::vcovCR()` seul (CR1 : 0,1526541887 ; 0,1137386126 ;
  0,0176520818).
- Cas justes égaux au modèle réajusté sur ses lignes, à 1e-8 : colonne
  caractère, facteur renivelé, `subset`, `NA`, `na.exclude`, poids nuls,
  données locales avec `subset` et `NA`, tibble avec `subset`, `subset`
  à répétitions, noms gardés après tri, noms non numériques.
- lme sur données triées : égal (copie gardée).
- mlogit : égalité avec le vecteur par situation et `vcovCL()` seul,
  valeurs fixées. Interaction de deux colonnes. Données longues
  réordonnées. Variable modifiée et index changé refusés. Colonne qui
  varie dans une situation refusée (676 situations, une valeur
  manquante dans une situation compte). Données larges, puis triées.
  Poids nuls refusés par le cadre pour six variances. Remède (sans ces
  situations, `~g`) égal à `vcovCL()` seul. `weights_kind`.
- lme avec `subset` et `NA` : remède écrit, essayé, égal à
  `clubSandwich::vcovCR()` seul.
- Ajustements sans cadre gardé : glm à `model = FALSE` (réponse `$y`)
  et lm à `model = FALSE` (valeurs ajustées plus résidus) calculés sur
  données intactes et refusés sur données triées, multinom binaire
  refusé, multinom sur matrice de comptes comparé par ses parts.
- glm à `model = FALSE` à réponse facteur, `cbind()` ou logique : le
  même ajustement lu par le nom et par le vecteur donne le même tableau,
  et les données triées sont refusées. Lignes de poids nul d'un glm
  binomial : la réponse gardée y vaut 0, sans faux refus.
- Modèle de termes transformés seuls, avec `subset` et `NA` : égal au
  vecteur, lignes retrouvées par leurs noms après un tri, refus une fois
  triées et renumérotées, le terme nommé (`log(frate)`). Colonne du
  modèle retirée des données : les autres sont comparées.
- Variables de petites valeurs (1e-9) : refusées sur données triées,
  avec et sans cadre gardé.
- Ajustement sans cadre ni réponse (glm, coxph) : refus et les deux
  remèdes égaux à la référence.
- mlogit de panel : `~id`, `"id"`, une colonne des données, l'index et
  une colonne ensemble.
- coxph avec `tt()` : refus pour CR0 et CR1, par le nom et par le
  vecteur. Remède égal à la variance robuste de l'ajustement.
- cph de rms qui a écarté 14 lignes : égal à `rms::robcov()` seul (CR0 :
  0,0103134 ; 0,0065219 ; 0,0064599) et à la route du vecteur, refusé
  une fois les données triées et renommées, la réponse nommée. Sans sa
  matrice de plan : refus sur la longueur, cause et remède de la classe.
- polr à `model = FALSE` avec trois lignes écartées : le refus nomme le
  cadre et non les données, et le remède (`model = TRUE`) est égal à la
  route du vecteur.
- Tolérances (règle du 18.12, 10 h 20) : 1e-8 ou 1e-10 pour lm et ivreg
  et pour un même ajustement relu deux fois, 1e-6 pour les classes
  estimées par un optimiseur, 1e-3 pour les valeurs fixées de mlogit et
  du lme. L'échec de clubSandwich sur le lme est une sentinelle : si
  l'amont le calcule un jour, le test se saute avec la marche à suivre.
- Contre-épreuve (version à 97 attentes du fichier) : sur les fichiers de
  `R/` de la base, 42 attentes échouent (36 échecs, 6 erreurs).

## Relecture du 18.12

La première version du lot comparait les colonnes de même nom et la
réponse `$y` à 1e-6 en écart absolu. Deux sondes indépendantes
(`dev/_source/2026-12-18/sondes/grappes2_relecture/`), jouées sur la base
et sur l'arbre, 131 ajustements sur données intactes et 24 sur données
triées après l'ajustement, ont montré :

- Deux refus à tort sur données intactes, `glm(model = FALSE)` à réponse
  facteur ou `cbind()` (la base les calculait).
- Un refus à tort de toute colonne des données d'un mlogit de panel.
- Des erreurs types fausses sans message, sur données triées, pour un
  modèle de termes transformés seuls, pour `lm(model = FALSE)`,
  `glm(model = FALSE, y = FALSE)` et `coxph(y = FALSE)`.
- Une cause fausse (« the data have been reordered ») pour un coxph avec
  `tt()`.

Les points 1, 2 et 6 sont écrits dans leur état corrigé. Après
correction, la sonde sur données intactes ne s'écarte de la base que par
les cas voulus (`subset` à répétitions et mlogit en données longues
calculés, les deux ajustements sans cadre ni réponse refusés, le coxph
avec `tt()` refusé avec sa cause). Des 24 cas triés, 19 rendaient sur la
base un tableau changé sans message, 7 dans la première version du lot,
aucun après correction. Rejoué sur la 0.14.1 : 17 tableaux changés sans
message sur données triées et l'erreur brute du coxph avec `tt()`.

Une troisième sonde (`probe5.R`, `probe6.R`) porte sur 32 ajustements
qui ont écarté des lignes pour valeurs manquantes, 9 de rms et 23
d'autres classes, lus sur données intactes puis sur données triées et
renommées. Sur la base, 17 rendent un tableau changé sans message et un
dix-huitième des erreurs types vides. Dans le lot, les trois cph de rms
dont le cadre ne se reconstruit pas rendaient encore un tableau changé,
et le refus sur la longueur accusait des données intactes. Après
correction, aucun des 32 ne rend un tableau changé : chacun est égal à
la route du vecteur ou refusé.

## Vu en passant

- lmer : une colonne de grappe hors du modèle (`cluster = ~cl`) est
  refusée comme « unknown variable » alors qu'elle est dans les données :
  `fit$call` sur un objet S4 échoue, `cluster_lookup_data()` ne cherche
  pas les données. `stats::getCall()` le permettrait. Non fait
  (fonctionnalité nouvelle pour lmer, à proposer).
- multinom sur une matrice de comptes (`cbind(a, b, c) ~ x`) : CR1
  refusé par la cause brute de sandwich (« invalid 'ncol' value (< 0) »).
- lme ajusté avec `keep.data = FALSE` : CR2 refusé par la cause brute de
  clubSandwich (« pas de méthode pour 'droplevels' … NULL »).
- multinom ajusté avec `summ` différent de 0 : il regroupe ses lignes
  (11 pour 189), et la colonne lue par son nom est refusée sur sa
  longueur par un texte qui accuse les données (« they have changed since
  the model was fitted »), sur la base comme sur l'arbre.
- zeroinfl à `model = FALSE` avec une variance en grappes : erreur brute
  de pscl (« predicted probabilities cannot be computed with missing
  newdata »), sur la base comme sur l'arbre.
