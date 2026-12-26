# ADR 2026-12-23 : modèles ajustés sur données imputées

**Statut** : fonctionnalité demandée par Amal le 23.12, choix de conception
délégués le même jour.

## Contexte

`table_regression()` refusait un objet `mira`, ce que rend `with()` sur des
données imputées par mice. Le message renvoyait vers `fallback`, qui
échouait aussi. Les autres outils lisent le résultat de `mice::pool()`.
Mesuré le 23.12 sur le même `mira` (gtsummary 2.7.0, modelsummary 2.6.0,
parameters 0.32.0) : le test global de gtsummary échoue, modelsummary sort
en erreur avec `vcov`, parameters ignore `vcov = "HC3"` sans le dire.

## Décision

spicy construit son tableau habituel dans chaque jeu imputé, puis combine.
mice et mitml ne sont pas appelés à l'exécution. Ils servent d'étalons dans
les tests.

- Entrées : `mira` et `mitml.result`. `mipo` et `mids` sont refusés, avec
  la marche à suivre.
- Classes : `lm()`, `glm()`, `glm.nb()`, `polr()`, `multinom()`, `coxph()`,
  `lmer()`, `glmer()`. Les autres sont refusées par leur nom.
- Coefficients et AME : règles de Rubin (1987, p. 76-77), degrés de liberté
  de Barnard et Rubin (1999, p. 949).
- Degrés de liberté des données complètes : ceux du tableau ordinaire, donc
  infinis là où spicy teste par z (Barnard et Rubin, p. 948). Un tableau
  sans information manquante est ainsi le tableau ordinaire.
  `df = "residual"` redonne les degrés de liberté de mice.
- Variances robustes et de grappes : calculées dans chaque jeu, puis
  combinées.
- Test d'un terme : statistique D1, sous `partial_f`. Le dénominateur suit
  le cas.
  - Un seul coefficient : les degrés de liberté de ce coefficient.
  - Degrés de liberté complets infinis : Li, Raghunathan et Rubin (1991),
    éq. 1.8 (p. 1067) si k(m - 1) > 4, éq. 1.9 (p. 1069) sinon.
  - Degrés de liberté complets finis et k(m - 1) > 4 : Reiter (2007,
    p. 503). Quand sa formule n'est pas valide, parce que les degrés de
    liberté complets sont trop petits, la cellule reste vide et la note le
    dit.
  - Degrés de liberté complets finis et k(m - 1) <= 4 : la règle du manuel
    Stata 19 (`mi estimate`), plafonnée aux degrés de liberté complets. Le
    plafond est de nous.
- R² et R² ajusté d'un `lm()` : règle de Harel (2009, p. 1113), estimation
  seule. Si un R² ajusté est négatif dans un jeu, la cellule reste vide.
  Remplacée le 25.12 par la standardisation avant combinaison, voir
  `2026-12-25-imputation-multiple-suite.md`.
- Refusés pour un modèle sur données imputées : AIC, BIC,
  log-vraisemblance, pseudo-R², coefficients standardisés, comparaison
  emboîtée, estimands de survie, `partial_chi2`.
- Refusés aussi : un niveau absent d'un jeu, une référence qui change d'un
  jeu à l'autre, un terme dont la base dépend des données (`poly()`,
  `ns()`, `scale()`) et diffère entre les jeux.
- Colonne `fmi`. `tidy()` rend `riv`, `lambda` et `fmi`, `glance()` rend
  `nimp`.

## Pesée

Combiner nous-mêmes coûte environ 1 000 lignes de R
(`R/regression_pool.R`), là où un appel à `mice::pool()` en aurait pris une
centaine. En échange, les variances robustes, les AME et les tests de
termes passent par la même voie que les coefficients. Rien du premier
ajustement ne s'imprime comme s'il était combiné : le code tient la liste
de ce qu'un tableau combiné peut montrer, et un test modifie les
ajustements 2 à m puis vérifie que chaque nombre imprimé a bougé.

Tester par z plutôt que sur n - p degrés de liberté écarte un peu le p d'un
`glm()` de celui de mice : .0024 contre .0027 sur l'exemple.

Pour le R², la moyenne sur les imputations avait d'abord été retenue, sur
la foi de van Ginkel (2019). Lecture faite, van Ginkel (2020, p. 186)
classe la règle de Harel devant la moyenne pour le biais. C'est aussi la
règle de van Buuren (2018, tableau 5.2) et de mice, donc un nombre que
l'utilisateur retrouve ailleurs. L'estimateur que van Ginkel propose en
2020 est moins biaisé encore. Il attend une implémentation à laquelle se
comparer.

Aucune source lue ne traite une base qui dépend des données. Le refus
repose sur notre argument : les colonnes ne mesurent pas la même chose d'un
jeu à l'autre. Sur l'essai, le F du terme valait 14,62 contre 15,12 avec
une base fixe.

## Preuve

- `mice::pool()` : estimations et erreurs types identiques pour `lm()`,
  `glm()`, `glm.nb()`, `polr()` et `coxph()`. Degrés de liberté d'un `lm()`
  à 2e-16.
- `mice::pool.r.squared()` : écart de 3e-16.
- `mice::D1()` : égal aux douze chiffres imprimés pour un `lm()`.
- Trois exemples imprimés du manuel Stata 19 sont reproduits dans R, hors
  des tests.
- Avec cinq imputations, `mice::D1()` donne 4 degrés de liberté au test
  d'un terme d'un seul coefficient : p = .0077, contre .000024 pour ce
  coefficient. spicy ne le suit pas dans ce cas.

## Limites

Ni D2 ni D3. `I(x - mean(x))` n'est pas détecté. Une liste simple, comme
celle de mitools, est lue comme des modèles séparés : passer par
`mice::as.mira()`.
