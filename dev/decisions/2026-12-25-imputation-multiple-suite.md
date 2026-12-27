# ADR 2026-12-25 : données imputées, suite

**Statut** : fonctionnalités demandées par Amal le 25.12 pour la 0.15, choix
de méthode délégués le même jour. Complète l'ADR du 23.12
(`2026-12-23-imputation-multiple.md`) et remplace sa règle du R².

## Contexte

L'ADR du 23.12 refusait, pour un modèle ajusté sur données imputées, les
coefficients standardisés, la comparaison emboîtée et les estimands de
survie. Le R² d'un `lm()` suivait la règle de Harel (2009). Une expression
comme `I(x - mean(x))` n'était pas détectée. `df = "residual"` était refusé
à `polr()`, alors que `mice::pool()` teste sur ces degrés de liberté.

## Décision

- Coefficients standardisés : standardisation dans chaque jeu, puis règles
  de Rubin, avec la variance du tableau ordinaire de chaque jeu. C'est la
  stratégie SP de van Ginkel (2020), qui conclut « with a slight preference
  for beta_SP and R2_SP » (p. 198). Van Ginkel et Karch (2024, p. 689) :
  « we recommend using standardisation before pooling as a combination
  strategy at all times ». L'erreur type par la méthode delta de l'article
  de 2020 n'est pas reprise.
- R² d'un `lm()` : R²_SP, la somme sur les colonnes du plan de la
  corrélation moyenne avec la réponse multipliée par le coefficient
  standardisé moyen (van Ginkel 2020, p. 191-192). Biais à N = 100, MCAR,
  rho² = .45 (tableau 2, p. 195) : SP .006, Harel .034, moyenne des R² .039.
- R² ajusté : le R²_SP dans la formule de `summary.lm()` (van Ginkel et
  Karch 2024, éq. 16, p. 678), avec le n et les degrés de liberté résiduels
  de l'ajustement. La cellule reste vide, et la note dit pourquoi, quand le
  n ou les degrés de liberté résiduels changent d'un jeu à l'autre.
- Comparaison emboîtée : statistique D1, le test de Wald combiné des
  coefficients que le second modèle ajoute. Van Ginkel (2019, p. 12) :
  « F_Ru is the preferred method for testing (Delta)R2 for significance ».
  Grund, Lüdtke et Robitzsch (2016, p. 25) : « D1 and D1* are the most
  reliable pooling methods available ». D2 n'est pas proposé : « This test
  should only be used as a rough guide » (van Buuren 2012, p. 159). D3 non
  plus : il demande la vraisemblance aux estimations moyennes, classe par
  classe, pour un gain que les sources ne montrent pas sur D1.
  - Un `lm()` sous sa variance classique : ligne du F de variation, degrés
    de liberté complets résiduels du grand modèle (van Ginkel 2019, p. 5-6).
  - Les autres classes et les variances robustes : lignes du test de Wald,
    F ou chi2 quand rien ne manque et que le tableau teste par z.
  - Les variations du R², du R² ajusté et du f² sont celles des R² combinés.
    Les variations d'AIC, de BIC et de déviance restent refusées.
  - Les deux modèles doivent venir des mêmes jeux imputés, et le second
    contenir tous les coefficients du premier. Sinon les cellules restent
    vides et un avertissement donne le motif.
- Estimands de survie d'un `coxph()` (RMST, différence de risque) : règles
  de Rubin sur l'échelle du tableau ordinaire. Le choix est de nous. Van
  Buuren (2012) ne traite ni l'un ni l'autre et renvoie par défaut aux
  règles de Rubin après une transformation qui rapproche de la normalité
  (p. 156). Le bootstrap utilise les mêmes tirages dans chaque jeu. Un
  `tau = "minmax"` qui donne un horizon différent d'un jeu à l'autre est
  refusé : l'horizon définit l'estimand.
- `df = "residual"` : ouvert à `polr()` et à `multinom()`, aussi hors
  imputation.
- Un terme calculé à partir d'une variable imputée, comme
  `I(x - mean(x))`, est refusé. Il est reconnu à ses valeurs : l'expression
  évaluée sur une moitié des lignes ne redonne pas ce qu'elle vaut sur
  toutes. `I(x^2)` passe.

## Ce qui est de nous

L'article de 2020 porte sur des prédicteurs continus. Le R²_SP est appliqué
ici aux indicatrices d'un facteur, aux produits, aux colonnes d'un
polynôme, aux moments pondérés et, sans constante, aux moments autour de
zéro. Ces extensions reposent sur une identité : dans un seul jeu, la somme
des corrélations multipliées par les coefficients standardisés est le R² de
tout ajustement par moindres carrés. Un modèle avec `offset()` sort de
cette identité : R² et R² ajusté restent vides, la note le dit.

Le R² ajusté compte les colonnes du plan, comme `summary.lm()`. RSquaredMI
compte les variables : les deux diffèrent dès qu'un facteur a plus de deux
niveaux.

## Étalons

Exécutés à la relecture du 26.12 sur l'arbre intégré :

- R² combiné égal à celui de `summary()` à 1e-15 quand les jeux sont
  identiques (facteur, interaction, sans constante, poids, poids nuls,
  valeurs manquantes restantes).
- nhanes2, m = 10, `chl ~ age + bmi` : R² = 0,451657663364, celui de
  `RSquaredMI::RsquareSP()` (0.2.1) à douze chiffres. R² ajusté 0,3733
  contre 0,4018, écart dû au seul compte des prédicteurs (3 colonnes
  contre 2 variables).
- Même exemple, `chl ~ bmi` contre `chl ~ age + bmi` : F = 3,95 (2 ; 9,15),
  p = ,058, comme `mice::D1()`.
- Logistique simulée, m = 8 : F = 1,577 comme `mice::D1()`. Dénominateur
  1577,5 contre 245,8 et p = ,193 contre ,195 : spicy part de degrés de
  liberté complets infinis là où il teste par z, mice de n - p.
- Bêtas standardisés de `refit` égaux à ceux de `mice::pool()` sur
  variables réduites (bmi : 0,59106884, erreur type 0,22480074).
- `coxph()` sur trois jeux identiques : RMST, erreur type et intervalle du
  tableau ordinaire, au chiffre près.

Rapportés par le lot, non rejoués : égalité avec `mitml::testModels()` pour
`glm()`, `polr()` et `lmer()`. Estimands égaux à `mice::pool.scalar()`.
Une simulation de 300 répliques (N = 100, quatre prédicteurs, rho² = ,455,
25 % MCAR, M = 25) où le biais du R² vaut ,023 sur données complètes, ,032
pour SP, ,050 pour Harel et ,048 pour la moyenne.

## Pesée

Environ 410 lignes nettes de R, dont 240 pour la comparaison emboîtée. Le
D1 des modèles emboîtés réutilise celui des termes (`partial_f`) : une
seule fonction calcule la statistique. Aucune dépendance nouvelle.
RSquaredMI (AGPL) sert d'étalon hors des tests, dans une bibliothèque
privée. Ses valeurs sont épinglées.

## Limites

- Les estimateurs du R² ajusté fondés sur R²_SP « lack a solid statistical
  theory » (van Ginkel et Karch 2024, p. 680). L'article les préfère
  pourtant aux autres sur simulation (p. 690).
- Le R² combiné n'existe que pour un `lm()`. Les pseudo-R² restent refusés.
- `I(x - mean(x))` n'est pas reconnu quand les données des ajustements ne
  sont plus retrouvées.
- `df = "residual"` d'un modèle mixte : n moins le rang du plan, alors que
  mice retranche aussi les paramètres de variance (207,9 contre 206,3 sur
  l'exemple du lot). Un `coxph()` les prend en nombre : mice compte les
  événements moins les coefficients.

## Complément du 27.12 : `ordinal::clm()`

Regroupement validé par Amal le 27.12. Un `clm` suit en tout la voie de
`polr` : seuils, effets non proportionnels et effets d'échelle sont
regroupés ligne par ligne, l'exponentielle est prise après. Les effets
non proportionnels portent le signe du tableau, opposé à celui de
`summary()` (fiche du 27.12 sur ce signe). Test en z, donc ddl de Rubin
(1987) à ddl complets infinis, comme pour `polr`. `nested = TRUE` teste
aussi le passage d'un prédicteur vers `nominal`. Un terme de `nominal`
n'a pas de test partiel : la cellule reste vide, avec un avertissement.

Rejoué le 27.12 sur 400 lignes simulées, m = 5 : estimations et erreurs
types de `mice::pool()` à six chiffres pour un `clm` simple, avec
`nominal` et avec `scale`. Moyenne et variance totale refaites à la main
pour un coefficient (0,9853423 et 0,1233099). `polr` regroupé à côté :
7e-7 sur les estimations, 4e-7 sur les erreurs types. 147 lignes nettes.

`clmm` reste refusé : la partie aléatoire du regroupement ne lit que des
objets lme4.

## Références

Les pages de Grund et al. (2016) sont celles du manuscrit des auteurs,
celles de van Ginkel (2019) celles du PDF de l'article, numéroté de 1 à 16.

- Grund, S., Lüdtke, O. & Robitzsch, A. (2016). Pooling ANOVA results from
  multiply imputed datasets: A simulation study. *Methodology*, 12(3),
  75-88. doi:10.1027/1614-2241/a000111
- van Buuren, S. (2012). *Flexible imputation of missing data*. Chapman and
  Hall/CRC. doi:10.1201/b11826
- van Ginkel, J.R. (2019). Significance tests and estimates for R² for
  multiple regression in multiply imputed datasets: A cautionary note on
  earlier findings, and alternative solutions. *Multivariate Behavioral
  Research*, 54(4), 514-529. doi:10.1080/00273171.2018.1540967
- van Ginkel, J.R. (2020). Standardized regression coefficients and newly
  proposed estimators for R² in multiply imputed data. *Psychometrika*,
  85(1), 185-205. doi:10.1007/s11336-020-09696-4
- van Ginkel, J.R. & Karch, J.D. (2024). A comparison of different measures
  of the proportion of explained variance in multiply imputed data sets.
  *British Journal of Mathematical and Statistical Psychology*, 77(3),
  672-693. doi:10.1111/bmsp.12344
