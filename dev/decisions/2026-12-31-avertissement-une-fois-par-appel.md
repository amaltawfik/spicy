# ADR 2026-12-31 : un avertissement du moteur est dit une fois par appel

**Statut** : décidé sous délégation le 31.12. Remplace les enveloppes posées
étape par étape plus tôt dans le cycle. Corrige un défaut publié par la 0.14.1.

## Contexte

Certains packages avertissent chaque fois que le cadre du modèle est
reconstruit : survival, nlme, AER ou `lm()` ajusté avec `model = FALSE`, quand
une variable a changé depuis l'ajustement ou qu'une fonction de la formule
avertit à chaque évaluation. Un tableau reconstruit ce cadre à de nombreuses
étapes : codages des facteurs, libellés, termes matriciels, niveaux de
référence, effets marginaux. La 0.14.1 répétait donc le même avertissement de 2
à 11 fois par tableau, selon le modèle.

Une première correction du cycle tenait un journal par tableau
(`.engine_warnings_open()`) et posait un gestionnaire,
`.engine_warnings_once()`, autour de cinq étapes. La relecture indépendante de
la tête `6c43c9b52` y a trouvé deux défauts.

Le premier : avec un facteur dans le modèle, l'avertissement revenait encore,
de 11 à 28 fois. Les étapes placées après la construction des cadres
(alignement, libellés, note, refus hors périmètre, mise en page empilée)
relisent le cadre hors de toute enveloppe.

| Modèle à un facteur | Fois dites, coefficients | Avec les AME |
|---|---|---|
| `coxph()` | 11 | |
| `survreg()` | 11 | 13 |
| `AER::tobit()` | 11 | 13 |
| `lm(model = FALSE)` | 11 | 13 |
| `nlme::lme()` | 25 | 26 |
| `nlme::gls()` | 26 | 28 |

Le second : deux enveloppes l'une dans l'autre perdaient l'avertissement. Le
gestionnaire intérieur inscrit le message au journal et le laisse passer. Le
gestionnaire extérieur le trouve alors au journal, le prend pour une
répétition et l'étouffe. Cas réel : un `feols()` dont la formule contient une
fonction qui avertit, 7 à 23 avertissements levés, aucun dit.

## Décision

1. Un seul gestionnaire entoure le corps entier de `table_regression()`.
   `table_regression_uv()`, `table_regression_outcomes()` et la mise en page
   empilée passent par `table_regression()`, donc par lui.
2. Un garde (`.engine_warnings$inside`) rend transparent un appel placé dans un
   autre. Les panneaux d'un tableau empilé laissent leurs avertissements au
   gestionnaire de l'appel extérieur, qui est seul à lire le journal.
3. Les cinq enveloppes d'étape et celle de `R/regression_extract.R` sont
   retirées.
4. Le reste ne change pas : un avertissement de spicy n'est jamais touché, et
   hors d'un tableau tout passe.

## Étalons

Mêmes modèles, même avertissement levé à chaque reconstruction du cadre,
compté par tableau.

| Tableau | Enveloppes d'étape | Sept enveloppes de plus et le garde | Appel entier |
|---|---|---|---|
| `coxph()`, coefficients | 11 | 2 | 1 |
| `survreg()`, avec AME | 13 | 2 | 1 |
| `nlme::lme()`, avec AME | 26 | 2 | 1 |
| `nlme::gls()`, avec AME | 28 | 4 | 1 |
| `coxph()` emboîtés et empilés | | 15 | 1 |
| `table_regression_uv()` | | 2 | 1 |
| `table_regression_outcomes()` | | | 1 |

Un `lm()` ou un `glm()` qui garde son cadre n'avertit pas : 0 avant, 0 après.

Deux blocs de `tests/testthat/test-regression_frame_survival.R` gardent la
décision. Le premier compte un avertissement par tableau pour `coxph()`,
`survreg()`, `AER::tobit()`, `nlme::lme()`, `nlme::gls()` et
`lm(model = FALSE)`, avec et sans AME, en modèles emboîtés, empilés et par
`table_regression_uv()`, puis vérifie que le journal et le garde sont rendus
vides. Le second vérifie qu'une enveloppe placée dans une autre dit
l'avertissement une fois et non zéro, puis zéro à la répétition, et qu'une
erreur rend le garde.

## Pesée

Trois autres voies ont été écartées.

Ajouter des enveloppes aux étapes qui manquaient : essayé, avec sept enveloppes
de plus. Il restait 2 à 4 répétitions, 15 en tableau empilé, et chaque étape
nouvelle qui relit le cadre rouvre le défaut. La mesure ci-dessus le montre.

Réécrire le corps de la fonction au chargement (`body<-`) : le code exécuté
n'est plus celui du fichier, ce qui gêne la lecture, la couverture et le
débogage.

Faire de `table_regression()` une coquille qui rappelle une fonction interne :
`missing()`, les valeurs par défaut paresseuses et `match.call()` ne se
comportent plus de la même façon de l'autre côté de l'appel.

Le coût de la voie retenue est typographique. Le corps de `table_regression()`
glisse de deux espaces, soit 3 300 lignes touchées dans le diff, 56 ajoutées et
22 retirées une fois les espaces ignorés. Huit instructions passent la largeur
de ligne et sont recoupées par le formateur. `git blame -w` ignore ce
glissement.

## Limites

- La clé du journal est le texte du message. Deux modèles d'un même tableau qui
  lèvent le même avertissement ne le disent qu'une fois, sans dire lequel. Le
  nom du modèle dans ces avertissements est l'objet d'une décision à part.
- Un avertissement levé hors de `table_regression()`, à l'impression ou au
  tracé, n'est pas compté. Mesuré : aucun.
- Le garde est un état du package. Il est rendu à la sortie de l'appel, erreur
  comprise.

## Références

R Core Team, aide de `conditions` (`withCallingHandlers()`,
`invokeRestart("muffleWarning")`).
