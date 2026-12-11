# ADR 2026-12-09 — AME marginal d'un modèle mixte généralisé, argument `ame_re`

**Statut** : décidé sous délégation le 2026-12-09, livré le 2026-12-10.
Le défaut `"marginal"`, qui change un comportement publié, a été validé
par Amal le 09.12, à la condition que ce soit le choix le plus solide
pour un package de référence et qu'aucune meilleure solution n'existe.
Les trois autres défauts possibles ont été examinés et écartés (voir
plus bas). Point 20 de la liste des améliorations que la 0.15 doit
contenir (Amal, le 09.12 : « on va faire le 1 à 24 pour 0.15 »).

## Contexte

Jusqu'à la 0.14.1, l'AME d'un glmer ou d'un glmmTMB est conditionnel aux
effets aléatoires estimés, et son erreur type ne compte que
l'incertitude des coefficients fixes. Sous un lien non linéaire, cette
quantité n'est ni l'effet pour un groupe typique ni l'effet moyen dans
la population. Sur le glmer logit de la sonde du plan, les trois valeurs
sont 0,1447 (conditionnel), 0,1736 (effets à zéro) et 0,1407 (marginal).

## Décisions

- **`ame_re = c("marginal", "conditional", "zero")`.** `"marginal"`
  intègre la prédiction sur la loi des effets aléatoires.
  `"conditional"` garde les effets estimés, c'est le calcul de la
  0.14.1. `"zero"` les met à zéro, c'est le groupe typique de ggeffects
  et d'emmeans.
- **Défaut : `"marginal"` là où il est calculé.** `ame_re = NULL` lit le
  défaut de la classe dans le registre des capacités. Une valeur
  demandée que la classe n'a pas est une erreur franche. Deux raisons.
  C'est la quantité que `margins` de Stata rend après `melogit`, `meglm`
  et `mepoisson` : « Option marginal is assumed where applicable if
  conditional(fixedonly) is not specified », et les prédictions
  conditionnelles aux effets estimés y sont refusées ([ME] melogit
  postestimation, p. 184, même texte p. 123 et 394). Et c'est la seule
  des trois qui donne l'effet moyen dans la population, ce qu'un AME
  annonce.
- **Mesure du 09.12 sur le défaut.** Logit à ordonnée aléatoire simulé :
  écart type 2, effet d'une variable binaire, 4 000 lignes, moyennes de
  20 simulations par cas. Le vrai effet moyen vaut 0,1477. La valeur
  conditionnelle, celle de la 0.14.1, donne 0,1692 avec 4 observations
  par groupe, 0,1574 avec 20 et 0,1477 avec 100. Le marginal donne
  0,1506, 0,1508 et 0,1469. Les modes conditionnels sont rétrécis (écart
  type 1,43 avec 4 observations par groupe, pour 2,01 estimé). La valeur
  conditionnelle dépend donc de la taille des groupes et ne tombe juste
  que pour de grands groupes. Script et sortie :
  `dev/_source/2026-12-09/item20/sim_trois_ame_taille_groupes.R` et
  `.txt`.
- **Autres défauts écartés.** Le conditionnel de la 0.14.1 : sa valeur
  dépend de la taille des groupes (mesure ci-dessus), son erreur type
  ignore l'incertitude des effets aléatoires et `margins` de Stata le
  refuse. Les effets à zéro : c'est l'effet pour un groupe typique,
  0,233 dans la simulation pour un effet moyen de 0,148. L'absence de
  défaut, avec un argument obligatoire : elle reporte un choix de
  méthode sur chaque utilisateur.
- **Par classe.** glmer, glmer.nb et glmmTMB sans zéro-inflation, hurdle,
  famille tronquée ni ordonnée : `"marginal"`. lmer et lme : lien
  identité, `"marginal"` se calcule comme `"zero"` et la note n'ajoute
  rien. glmmTMB à zéro-inflation ou hurdle : `"conditional"`, avec
  `"zero"` disponible. stanreg et brms : `"conditional"` seul.
- **Calcul.** Pour chaque ligne, la part aléatoire du prédicteur
  linéaire suit N(0, z'Dz), quelle que soit la structure des effets
  aléatoires. L'intégrale est à une dimension : quadrature de
  Gauss-Hermite. Le nombre de nœuds part de 100 et double tant que la
  moyenne ou sa dérivée bouge, pour une ligne ajustée, de plus de 1e-6
  de sa valeur. Le dénominateur a pour plancher la moyenne de la
  colonne : une ligne où la dérivée est presque nulle ne pèse rien dans
  la moyenne affichée et ne doit pas faire doubler les nœuds. Le nombre
  reste ensuite fixe pour tout le modèle. Plafond : 1 600 nœuds. Les
  nœuds de poids nul sont retirés de la règle (il en reste 920 sur
  1 600), ce qui écarte le produit 0 × ∞ sous un lien log.
- **Avertissement de précision.** Il mesure ce que le tableau affiche,
  une moyenne sur les observations : le déplacement relatif de la
  prédiction moyenne et de la dérivée moyenne entre les deux dernières
  règles. Il sort au-dessus de 1e-4, seuil sous lequel l'écart ne se
  voit pas dans un tableau. Mesures de l'agent contre `integrate()` :
  100 nœuds suffisent jusqu'à un écart type de 3 sur l'échelle logit
  (erreur 1e-7), 400 à 5, 800 à 8, 1 600 à 12. Une quadrature qui n'est
  pas finie est un refus classé, qui donne l'écart type en cause.
- **Erreur type : méthode delta sur (β, θ) joints**, θ étant les
  paramètres de variance. La matrice est 2H⁻¹ pour glmer,
  `vcov(full = TRUE)` pour glmmTMB, le sandwich complet sous CR0 et CR1.
  Mesure du 09.12 : laisser θ de côté change l'erreur type de moins de
  0,1 % sur les exemples logit et de 6 % sur un Poisson log, avec une
  corrélation entre β et la variance de 0,17 à 0,78. `margins` applique
  la méthode delta à e(b), qui contient β et les variances ([R] margins,
  p. 1724 ; [ME] meglm, p. 115). C'est une inférence de lecture : le
  manuel ne l'écrit pas en une phrase.
- **Mise en œuvre.** Une classe enveloppe `spicy_ame_re` que
  marginaleffects dérive, sur le modèle de `spicy_mgcv_sandwich`. D(θ)
  est relu par `VarCorr()` sur une copie de l'ajustement. Deux
  garde-fous refusent plutôt que de rendre un résultat faux : la somme
  des carrés des lignes de Z reconstruite doit égaler celle de
  l'ajustement, et D doit bouger quand θ bouge.
- **Structures de covariance de glmmTMB.** us, diag, cs, ar1, ou, exp,
  gau, toep, rr et homdiag sont calculées et égales à l'étalon construit
  sur Z. `equalto`, `mat()` et `propto()` sont refusées. Règle : une
  structure qui n'a pas été vérifiée contre l'étalon est refusée, pas
  calculée.
- **Erreur franche quand le marginal ne se calcule pas**, même sous le
  défaut. Un estimand qui changerait en silence selon un détail de
  l'ajustement serait pire qu'une erreur. Les cas : glmer avec
  `nAGQ = 0`, Hessienne indisponible, matrice jointe non finie ou non
  définie positive sur le bloc (β, θ), glmmTMB avec `map` (dont
  `equalto`), `mat()` et `propto()`, une variable de la partie aléatoire
  transformée par une fonction de l'ensemble des données sans `predvars`
  (par exemple `I(x - mean(x))`), un terme qui ne se retrouve pas dans
  le Z de l'ajustement, une moyenne qui n'est pas l'inverse du lien
  appliqué au prédicteur linéaire. Chaque refus nomme sa cause, propose
  `"conditional"` et `"zero"`, puis le remède propre à la cause quand il
  en existe un (`nAGQ = 1`, installer numDeriv, rendre les données
  accessibles ou réajuster avec `calc.derivs = TRUE`).
- **Bases dépendantes des données dans la partie aléatoire**
  (`scale()`, `poly()`, `ns()`). Z se reconstruit sur les données
  décalées avec les `predvars` gardés par l'ajustement. Un relecteur
  avait mesuré 8 % d'écart avec l'intégration numérique avant cette
  correction, l'accord est exact après. Le garde-fou compare Z terme par
  terme et vérifie qu'une ligne ne dépend pas des autres.
- **Zéro-inflation.** Le prédicat lit la formule de la composante,
  effets aléatoires compris. Un `ziformula = ~ 0 + (1 | g)` passait pour
  un modèle sans zéro-inflation.
- **Hessienne de lme4 au-delà de 10 000 lignes.** lme4 ne la stocke
  plus. Elle est recalculée par différences finies, pour le coût d'un
  second ajustement environ. L'aide le dit et nomme `calc.derivs`.
- **`na.action = na.exclude`.** `predict()` rend alors les lignes
  écartées en NA. Les prédictions sont ramenées aux lignes du cadre du
  modèle, et une longueur qui ne correspond pas est un refus classé.
- **Note.** Elle nomme la quantité. Dans un tableau qui mêle un modèle
  mixte sous lien identité et un modèle mixte généralisé, la phrase
  désigne les modèles qu'elle concerne.
- **Étalons.** Le tableau 10.1 d'Agresti : 25/1144 = 0,021853, erreur
  type appariée 0,013498, calculés 0,021853005 et 0,013498086. Les
  formes fermées des liens log et probit (Zeger, Liang et Albert 1988,
  p. 1054). Une simulation de Monte-Carlo pour une pente aléatoire
  (écart de 0,23 erreur type de simulation).

Les pages de Stata et de la littérature ont été lues par l'agent du lot.
Sa fiche, avec les citations, est dans
`dev/_source/2026-12-09/item20/lecture_stata_litterature.md`.

## Taille

Commit `47260ade` : 955 lignes ajoutées et 44 retirées dans neuf
fichiers de `R/`, dont un fichier nouveau, et 1 283 lignes de tests. Les
six commits de correction qui ont suivi l'audit, de `7507f58e` à
`25958969`, ajoutent 145 lignes à `R/` (44 retirées) et 172 aux tests.
`R/regression_ame_marginal.R` fait 757 lignes et son fichier de tests
1 277. Aucune dépendance nouvelle : la `DESCRIPTION` n'est pas touchée,
et numDeriv, déjà suggéré, ne sert qu'à recalculer une Hessienne que
lme4 n'a pas stockée.

Le plan estimait 250 à 400 lignes. Il comptait la quadrature et
l'enveloppe. La matrice jointe de chaque moteur, la reconstruction de Z
avec ses garde-fous et les refus n'y figuraient pas. La plus petite
option gardait le conditionnel et ajoutait `"zero"`, en quelques
dizaines de lignes. Elle laissait le défaut sur une valeur qui dépend
de la taille des groupes (mesure du 09.12).

## Ce qui reste

- AME marginal des modèles à zéro-inflation, hurdle, famille tronquée
  et ordinale : lot séparé (une intégrale à une dimension par partie
  pour les deux premiers). D'ici là, ces classes gardent le
  conditionnel, avec le même défaut de principe. La note du tableau
  nomme le calcul.
- Durée. Le marginal coûte 2 à 3,2 fois le conditionnel de 2 000 à
  50 000 lignes (mesures de l'auditeur, un essai par taille, lme4 et
  glmmTMB). À 100 000 lignes, un glmer s'ajuste en 269 s, son AME
  conditionnel prend 47 s et son AME marginal 292 s, dont 172 s pour la
  Hessienne numérique que `calc.derivs = TRUE` évite (mesure de l'agent
  du lot).
- La Hessienne que lme4 stocke vient de différences finies. L'erreur
  type marginale s'écarte de 1e-6 à 2e-3 d'un calcul refait avec
  numDeriv, et de 1 % sur un ajustement que lme4 signale comme mal
  convergé. C'est la matrice dont lme4 tire `vcov()`. Non corrigé.
- glmmTMB à variance effondrée : le bruit du jacobien en θ laisse un
  écart de 1e-3 sur l'erreur type. Non corrigé.
- ordbeta passe le garde-fou sur la moyenne de la réponse, puisque
  glmmTMB rend `plogis(eta)`. La liste du registre l'exclut et reste
  nécessaire.
- Un glmer ou un lmer ajusté avec `offset =` en argument n'a pas d'AME,
  sous aucune des trois valeurs : `predict(newdata =)` de lme4 2.1 omet
  cet offset. L'avertissement le dit et propose d'écrire l'offset dans
  la formule. L'ICC et le R² de Nakagawa d'un tel modèle diffèrent aussi
  de ceux du modèle écrit avec `+ offset()` (point C.21 de
  `dev/points_ouverts_findings.md`).
- lme4 1.x n'est pas sur la machine. Le chemin sans `reCovs` est testé
  en retirant l'attribut sous lme4 2.1, et le garde-fou sur θ refuse si
  `VarCorr()` ne suit pas.
- Quatre références de méthode ajoutées à la bibliographie du
  mainteneur le 09.12 : Hedeker et al. (2018), Heagerty (1999), Pavlou
  et al. (2015), Skrondal et Rabe-Hesketh (2009). Elles n'ont pas été
  lues pour ce lot.

## Vérification

Tests du lot à la livraison, au rapport de son agent : 128 fichiers,
3 603 blocs, 32 569 attentes, 0 échec, 0 erreur, 36 blocs sautés. Avant
et après sur trois modèles : lmer sleepstudy 10,47 (1,55) inchangé,
glmer cbpp de −0,11, −0,12 et −0,14 (0,03) à −0,12, −0,13 et −0,16
(0,04), glmmTMB Salamanders 2,26 (0,43) devenu 2,26 (0,47).

Après l'intégration sur main, j'ai relancé quatorze fichiers sur l'arbre
fusionné : 5 573 attentes, 0 échec.

Audit du 2026-12-10, par un agent qui n'avait pas écrit le lot. Son
étalon ne passe ni par `predict()` ni par le code du lot : prédicteur
linéaire par la matrice du modèle, variance écrite à la main pour chaque
modèle, quadrature de statmod à 400 nœuds contrôlée par `integrate()`,
matrice jointe tirée de sa propre Hessienne. Résultats :

- Estimations : écart relatif d'au plus 3e-9 sur une quarantaine de cas
  (facteurs, interactions, `poly()`, `ns()`, `scale()`, pentes
  corrélées ou non, facteurs croisés et emboîtés, poids de fréquence,
  `subset`, offset dans la formule, `nAGQ` de 1 à 15, glmer.nb).
- Formes fermées : au plus 4e-9 pour le probit et le log (Poisson,
  Gamma, nbinom1, nbinom2, Tweedie, genpois).
- Erreurs types : de 1e-6 à 8e-4 de son calcul delta, et glmer égale
  glmmTMB dans la même marge quand leurs vraisemblances sont égales.
- Structures de glmmTMB : ar1, diag, homdiag, rr et us exactes. Les
  refus de cs, toep et hetar1 sur ses exemples sont fondés (Hessienne
  non définie positive).

Il a relevé sept constats, corrigés par les six commits :

- Erreur R brute sous `na.action = na.exclude`, pour glmer et glmmTMB.
  Après correction, le résultat est celui du même modèle sous `na.omit`.
- Avertissement de précision qui annonçait 0,016 pour un AME juste à
  1,75e-5 près (logit, écart type des effets aléatoires de 23,4). Après
  correction, aucun avertissement sur ce cas, et un avertissement à
  0,0014 quand le plafond est abaissé à 200 nœuds pour un écart type
  de 8.
- Remède « `nAGQ = 1` » proposé quelle que soit la cause, et refus d'une
  famille tronquée ou à zéro-inflation qui ne donnait pas sa raison.
- Note dite une fois pour un tableau qui mêle lmer et glmer.
- Avertissement qui accusait des données modifiées pour un `offset =`
  en argument.
- Durée d'un `compois()` : mesurée après coup sur 100 lignes, le
  marginal prend 1,24 fois le conditionnel. Le temps part dans les
  réévaluations de TMB, pas dans la quadrature. Rien à changer.

Tests des corrections, au rapport de l'agent, sous `CI=true` : 26 blocs
du fichier du lot, 113 tests avec les messages de refus, 394 tests sur
douze fichiers voisins, 0 échec partout, aucun instantané modifié.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
