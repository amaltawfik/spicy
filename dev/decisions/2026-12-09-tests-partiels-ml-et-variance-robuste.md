# ADR 2026-12-09 — Test global d'un terme pour Cox, survreg et polr, tests partiels sous variance robuste

**Statut** : décidé sous délégation le 2026-12-09. Point 15 de la liste
des améliorations que la 0.15 doit contenir (Amal, le 09.12 : « on va
faire le 1 à 24 pour 0.15 »).

## Contexte

Les jetons `partial_chi2` et `partial_f` donnent le test global d'un
terme, celui qu'on lit pour un facteur à plusieurs niveaux.
`partial_chi2` n'existait pas pour `coxph`, `survreg` et `polr`.

Le lot a fait apparaître deux défauts. Sous un `vcov` robuste, le
`partial_chi2` d'un glm restait le rapport de vraisemblance classique
(publié dans la 0.14.1), et le `partial_f` d'un lm, nouveau dans ce
cycle, restait le F classique. Le test d'un terme ne suivait donc pas
la variance que les lignes de ses coefficients utilisaient.

## Décisions

- **Variance classique : rapport de vraisemblance de type II.** Le
  modèle est réajusté sans le terme par `update()`, sur les lignes du
  modèle complet. Étalons retrouvés : coxph 13,7689 (égal à
  `car::Anova()` et à `drop1()`), survreg 13,7566, polr 108,239.
- **Variance robuste : Wald de type II**, b'V⁻¹b sur la matrice des
  lignes de coefficients (coxph : 14,1272). Un rapport de vraisemblance
  ne se lit pas sous une variance robuste, et Stata le refuse après une
  estimation robuste.
- **Type III : Wald**, comme pour les modèles mixtes. Le glm garde son
  type III en rapport de vraisemblance sur le design en somme nulle.
- **glm sous variance robuste** : Wald robuste de type II, là où la
  0.14.1 affichait le rapport de vraisemblance classique (3,985 au lieu
  de 4,52 dans l'exemple du lot).
- **lm sous variance robuste** : F de Wald, F = W/q, là où la 0.14.1
  affichait le F classique (8,1731, égal à `car::Anova(l, vcov. = V)`).
  La note dit « partial Wald F statistic ».
- **La loi du F de Wald est celle des lignes de coefficients du même
  modèle.** Des lignes en t(d) donnent F(q, d). Des lignes en z donnent
  F(q, ∞), dont le p est celui du χ²(q). L'argument `df` s'y applique :
  `"clusters"` donne (q, G − 1), `"residual"` le ddl résiduel, `Inf` le
  χ². La ligne d'un terme et celles de ses coefficients ne se
  contredisent donc pas.
- **lm sous CR0 à CR3, sans `df` : test HTZ** de
  `clubSandwich::Wald_test()`. Les coefficients y ont chacun leur ddl de
  Satterthwaite, il n'y a pas de dénominateur commun. Le package emploie
  déjà HTZ pour le test de changement entre modèles emboîtés et pour le
  F global de `table_continuous()`. Pour un terme à un ddl, HTZ redonne
  le t de Satterthwaite du coefficient. Sur un lm à 8 grappes : F = 9,182
  sur (2 ; 4,289), p = 0,028, égal à `Wald_test()`, et pour un terme à
  un ddl F = 27,311 = (−5,226)². Le ddl résiduel (28) aurait donné un p
  trop petit. La note nomme la méthode.
- **Le χ² de Wald reste sur χ²(q)** quel que soit `df`, pour le glm, les
  modèles à vraisemblance et les modèles mixtes.
- **Échec d'un réajustement ou du test HTZ** : cellule vide et
  avertissement `spicy_undefined_stat`. Pas de repli silencieux sur une
  autre statistique.
- **Le modèle complet est réajusté une fois, par le chemin des
  réajustements réduits.** Ses avertissements sont ceux du modèle (poids
  non entiers d'un polr, coefficient infini d'un Cox) : un réajustement
  réduit qui les répète n'échoue plus, il n'échoue que sur un
  avertissement nouveau. Sa log-vraisemblance doit être celle de
  l'ajustement. Si elle s'en écarte, les données ont changé depuis
  l'ajustement : toutes les cellules du modèle restent vides et un seul
  avertissement le dit, dans les termes du garde-fou des AME. Avant
  cette règle, un polr à poids non entiers n'avait aucun test, et un
  tableau fait après une modification des données affichait 20,07 là où
  le modèle ajusté donnait 1,45.
- **La tolérance de cette comparaison dépend de l'optimiseur.** Mesuré
  le 09.12 en réajustant chaque modèle depuis six points de départ :
  deux chemins vers le maximum s'accordent à 2e-15 près pour coxph et
  survreg (Newton-Raphson), à 2,3e-7 près pour polr (BFGS). La tolérance
  vaut 1e-9 pour les premiers et 1e-5 pour polr. Une tolérance unique de
  1e-9 aurait vidé les cellules d'un polr ajusté sur une autre machine,
  avec un message qui accuse à tort les données. Pour un polr, le
  garde-fou ne voit donc qu'un changement qui déplace la
  log-vraisemblance de plus de 1e-5 de sa valeur. Script :
  `dev/_source/2026-12-09/partial_tests/probe_path_dependence.R`.
- **Les ddl du rapport de vraisemblance comptent les coefficients
  estimés.** `logLik()` d'un survreg compte aussi les coefficients
  aliasés, ce qui donnait 0,12 (3), p = 0,989, pour un test à 2 ddl
  (p = 0,942). Un terme qui n'ajoute aucun coefficient estimable a une
  cellule vide.
- **Un rapport négatif au-delà de l'arrondi** laisse la cellule vide
  avec un avertissement. Le modèle complet n'a alors pas atteint son
  maximum, et afficher 0 le cacherait.
- **Refus** : `frailty()` et `ridge()` de survival. Retirer un terme
  pénalisé ne teste pas ce terme.
- **coxph à poids non entiers** : survival rend d'office une variance
  robuste. Le test est donc un Wald, et la note le dit.
- **Tailles d'effet partielles** : elles gardent le F classique, parce
  que ce sont des fonctions des sommes de carrés. L'aide le dit.
- **Contrat.** Un test confronte, classe par classe, la liste des
  classes qui ont un test partiel au registre des capacités.

Les valeurs ci-dessus ont été sondées par l'agent du lot pendant
l'écriture. Les tests les fixent.

## Taille

Commit `9a74f37b`. Le code des tests de terme passe de 820 à 1 430
lignes (`R/regression_partial.R`). En tout, 953 lignes ajoutées et 106
retirées dans 14 fichiers de `R/`. Les tests prennent 1 503 lignes, dont
un fichier nouveau de 35 tests, tous sautés sur CRAN. Aucune dépendance
nouvelle : car sert d'étalon dans les tests, et clubSandwich était déjà
appelé pour le test HTZ des modèles emboîtés.

La plus petite option était de refuser `partial_chi2` et `partial_f`
sous une variance robuste, en une vingtaine de lignes. Elle retirait le
test global d'un facteur aux tableaux qui en ont le plus besoin, ceux
des données en grappes. Le Wald robuste reprend la matrice d'hypothèse
des modèles mixtes, déjà écrite et testée, ce qui limite ce qu'il
ajoute à entretenir.

En plus du plan, la phase de tests a imposé trois corrections : le
réajustement d'un `tobit` passe par `AER::tobit()`, les indices de terme
d'un `coxph.penal` sont bornés aux coefficients, et les notes d'un
tableau empilé (`layout = "stacked"`) nomment le test de chaque panneau
quand ils diffèrent.

L'audit a ensuite demandé cinq commits de correction, de `82df3da4` à
`89a2c036` : 561 lignes ajoutées et 62 retirées dans six fichiers, dont
344 lignes de tests. `R/regression_partial.R` fait maintenant 1 572
lignes. Le fichier de tests du lot en fait 1 558, pour 43 blocs.

## Ce qui reste

- polr avec poids de fréquence et `vcov = "CR1"` : refusé par un message
  qui trompe, et sandwich rend sur ce modèle des erreurs types fausses.
  Reproduit le 09.12, détail au point C.3 de
  `dev/points_ouverts_findings.md`. Aucun nombre faux n'est affiché.
- `ordinal::clm()` n'a pas de test de terme. Hors du point 15.
- Un appel qui porte des valeurs de départ (`init` de `coxph`, `start`
  de `polr`) : cellules vides et un avertissement par terme (point C.11
  du même fichier).
- Un modèle qui n'a pas convergé à l'ajustement : ses tests de terme ne
  valent pas mieux que lui et rien ne le dit (C.12).
- Un avertissement que le cadre de données redonne à chaque évaluation
  est répété par le tableau (C.13).

## Vérification

Audit du 2026-12-09, par un agent qui n'avait pas écrit le lot : treize
scripts sur des données réelles, avec `car::Anova()`, `drop1()` et des
réajustements à la main pour étalons. Ses constats ont donné les cinq
commits de correction et les points C.11 à C.13. J'ai relancé les treize
scripts avant et après ces commits. Six sorties sont identiques, les
sept autres changent sur les cas corrigés :

- polr à poids non entiers : trois cellules vides avant, 116,10, 53,63
  et 14,56 après.
- Cox dont un coefficient part à l'infini, Cox dont `Surv()` avertit sur
  le statut, polr dont le plan perd une colonne au départ : cellules
  vides avant, valeurs après.
- survreg avec une interaction aliasée : 0,12 (3) avant, 0,12 (2) après.
- survreg avec un prédicteur colinéaire : 0,00 (1) et p = 1 avant,
  cellule vide et avertissement après.
- Données modifiées après l'ajustement : 20,07 affiché avant, cellules
  vides et un seul avertissement après.
- Matrice de Wald singulière : l'avertissement en donne la raison, et
  la note d'un tableau dont toutes les cellules sont vides nomme le
  test de Wald.

Un écart demeure avec `car::Anova()`, et le tableau a raison. Sur un
polr ajusté avec `subset = Type != "Terrace"`, polr retire la colonne du
niveau absent : le terme `Type` a deux coefficients estimés et son test
a 2 ddl (18,72, p = 0,00009). car 3.1.5 en annonce 3 (p = 0,00031).
Refait à la main le 10.12, la différence des `logLik()` donne 2.

Barrière des 9 et 10 décembre.

- Suite complète sur `89a2c036` : 8 171 blocs, 56 871 attentes réussies,
  1 échec, 0 erreur, 105 blocs sautés. L'échec venait d'un test de
  `test-cov100-frame_validate.R` qui fixait le défaut réparé par
  `e12b529c` (modèle nul du test LR des effets aléatoires, hors de ce
  lot). Test corrigé par `8e481e58` et relancé seul dans le mode de la
  suite : 10 blocs, 36 attentes, 0 échec. La suite entière n'a pas été
  relancée après cette correction.
- Sur `8e481e58`, arbre inchangé du début à la fin. Les trois fichiers
  de rendu : 523 attentes, 0 échec. Les onze fichiers lancés hors CI
  pour Stan : 9 677 attentes, 1 échec. Deux lignes de l'instantané des
  messages de refus étaient restées à l'ancien texte, dans la section
  Stan, qui ne tourne que hors CI. Le message nomme maintenant `coxph`,
  `survreg` et `polr`. Instantané mis à jour (`55480598`) et fichier
  relancé : 160 attentes, 0 échec. Les deux checks ont tourné avant
  cette mise à jour, qui ne touche que ces deux lignes.
- Check sans les packages suggérés (`_R_CHECK_DEPENDS_ONLY_`) : 0 erreur,
  0 avertissement, 0 note.
- Check fidèle à CRAN (`NOT_CRAN = "false"`, contrôles distants,
  manuel) : 0 erreur, 0 avertissement, 1 note. L'identifiant ROR est dit
  « possibly invalid », comme aux barrières précédentes.
- pkgdown, orthographe, sentinelle ASCII et air : rien à signaler.
