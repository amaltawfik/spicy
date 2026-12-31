# ADR 2026-12-30 : régression bêta à support étendu de `betareg()`

**Statut** : conception déléguée. Lève le refus des ajustements
`betareg::betareg()` dont la réponse contient 0 ou 1.

## Contexte

Depuis sa version 3.2, `betareg()` ajuste de lui-même une régression bêta à
support étendu (`dist = "xbetax"`, Kosmidis et Zeileis 2026) quand la
réponse contient 0 ou 1. Les composantes de cet ajustement s'appellent `mu`,
`phi` et `nu`, celles d'une régression bêta `mean` et `precision`. spicy
lisait `mean`, ne trouvait aucun coefficient et refusait le tableau en disant
que ses lignes avaient été désactivées. Avec une colonne AME, le tableau
sortait avec des cellules vides à la place des coefficients.

## Décision

- Un accesseur unique, `.betareg_part()`, lit les composantes d'un
  ajustement `betareg` sous l'un ou l'autre nom.
- Les coefficients portent sur le paramètre de position d'une variable
  latente, que la réponse censure à 0 et à 1. La note le dit. Le titre est
  « Extended-support beta regression ».
- ν est une statistique d'ajustement, `"nu"`, sur la ligne qui suit φ. Elle
  est dans le tableau par défaut quand le modèle l'estime. Un ν fixé dans
  l'appel n'est pas une estimation : il n'a pas de ligne et la note donne sa
  valeur.
- `exponentiate = TRUE` donne « exp(B) » et jamais « OR ». Le rapport
  μ/(1 − μ) est la cote d'une position de la variable latente, pas celle de
  la réponse. L'article ne parle nulle part de rapport de cotes.
- L'AME porte sur l'espérance de la réponse observée, valeurs 0 et 1
  comprises. Elle dépend de tous les paramètres. Un prédicteur de la seule
  précision a donc sa ligne d'AME, comme celui de la partie de zéros d'un
  modèle à inflation de zéros, et l'erreur type compte l'incertitude de la
  précision et de ν.
- `"CR0"` et `"CR1"` : `sandwich::estfun()` s'arrête pour ces ajustements.
  spicy dérive numériquement la log-densité de chaque ligne et forme le même
  sandwich. Les `HC*` restent refusés, faute de définition.
- `"pseudo_r2_ferrari"` est refusé avec son motif : le lien envoie une
  réponse de 0 ou 1 à l'infini et betareg n'en donne pas.
- L'optimiseur de betareg déplace tous les coefficients du même pas. Avec un
  prédicteur de grandes valeurs (une année, un revenu), il s'arrête loin du
  maximum et déclare avoir convergé. spicy lit le gradient que l'ajustement
  garde. Au-delà d'un centième d'erreur type, le tableau porte la note de
  non-convergence et l'avertissement conseille de centrer ou de changer
  d'unité.
- Dans un petit échantillon, la vraisemblance peut croître avec ν sans
  atteindre de maximum. L'ajustement s'arrête alors à un ν très grand.
  L'avertissement conseille de fixer ν dans l'appel ou de modéliser la
  précision.
- Un modèle dont aucun coefficient n'est trouvé est refusé pour ce motif. Le
  message ne parle de lignes désactivées que si un argument de l'appel les
  a désactivées. Il nomme alors cet argument.

## Étalons

Rejoués le 30.12, betareg 3.2-6 et marginaleffects 1.0.0 :

- Exemple de l'article (`LossAversion`, tableau 2, p. 14, colonne XBX) : les
  onze coefficients de la moyenne et de la précision, log ν et leurs erreurs
  types au millième, log-vraisemblance -71,8, AIC 167,7 et BIC 219,8.
- Lignes contre `summary()`, à la précision des nombres.
- AME contre l'intégrale de la densité, pente et gradient calculés à la main,
  sur cinq ajustements (ν fixé ou estimé, précision constante ou modélisée,
  facteur, interaction, offset, poids) : estimations à 1e-11 près, erreurs
  types à 2e-6 près avec la dérivée de Richardson et à 1e-3 près avec la
  différence avant que marginaleffects prend par défaut.
- Sans l'incertitude de ν, l'erreur type d'une AME change d'un facteur 0,4 à
  1,7 sur ces ajustements.
- Scores : somme nulle à 2e-5 près. Sur un ajustement bêta ordinaire, la même
  routine redonne `sandwich::estfun()` à 3e-12 près et `vcovCL()` à 6e-12
  près. CR0 et CR1 contre le sandwich à la main : 3e-8 au plus.
- Une ligne de poids nul ou une valeur manquante donne le tableau de
  l'ajustement sans cette ligne.
- 128 appels sur des ajustements `dist = "beta"`, avant et après : 126
  identiques. Les deux `glance()` ont la colonne `nu` en plus.

## Pesée

460 lignes nettes dans `R/`, dont 310 de code, sans fichier neuf, et 660
lignes de tests. Deux parties s'en iront si les packages amont les
rendent inutiles : la classe d'ajustement passée à marginaleffects (cinq
méthodes, parce que ses erreurs types laissent ν de côté) et le calcul des
scores (parce que betareg n'en a pas pour ces ajustements).

## Limites

- `vcov()` de betareg vient de la même optimisation à pas fixe. Cette limite
  est levée le 31.12 : voir la suite ci-dessous.
- Un ν qui part à l'infini ne déclenche la note que si le gradient restant
  dépasse le seuil. Sinon la ligne `nu` seule le montre. Sur 16 échantillons
  simulés de 90 lignes, trois ajustements `y ~ x + k` ont dépassé 40 s de
  calcul, ν croissant, et un ajustement `y ~ x | z` s'est arrêté à ν = 476.
- Une hiérarchie `nested = TRUE` ne vérifie pas que les modèles ont la même
  famille. Un modèle bêta face à un modèle à support étendu testerait ν à sa
  borne.
- Les `HC*`, `table_regression_uv()` et les données imputées restent refusés
  pour `betareg`, avec leur motif.

## Suite du 2026-12-31 : la variance (lot 35b)

`betareg()` laisse à `optim()` la hessienne d'un ajustement à support étendu
et celle de tout ajustement fait sous `hessian = TRUE` : des différences
finies à pas de 1e-3 sur chaque coefficient, quelle que soit l'unité du
prédicteur. Mesure sur six ajustements de 400 lignes, un revenu ou une année
civile parmi les prédicteurs (cas du lot 46, refaits par le lot 35b,
`lot35/204_old.out` et `lot35/204_new.out`) :

| Ajustement | Distance vraie | Note avant | Note après | z avant | z après | z au maximum |
|---|---|---|---|---|---|---|
| revenu 1 | 14,7 | 16,1 | 14,9 | 15,4 | vide | 7,24 |
| revenu 2 | 8,42 | 5,55 | 7,67 | 8,87 | 8,22 | 5,22 |
| revenu 3 | 7,02 | 3,96 | 6,78 | 8,79 | 8,22 | 4,76 |
| année 1 | 5,39 | 2,52 | 5,59 | 971 | 7,74 | 4,12 |
| année 2 | 12,8 | 10,0 | 12,8 | 1 710 | vide | 5,43 |
| année 3 | 7,50 | 2,47 | 7,54 | 1 290 | 10,0 | 5,81 |

Les distances sont en erreurs types. « z au maximum » est le rapport du même
coefficient dans le modèle écrit avec le prédicteur centré et réduit, qui
atteint son maximum. « z après » se lit au point où l'optimiseur s'est
arrêté : la variance y est juste, les coefficients ne le sont pas. La note de
non-convergence donne la distance.

Décision. La variance d'un tel ajustement est celle de la log-vraisemblance
des lignes, dérivée dans les prédicteurs linéaires de la moyenne et de la
précision et dans log(ν), comme pour pscl et flexsurv. Elle remplace celle de
l'objet une fois, à l'entrée du tableau (`.betareg_with_hessian()` dans
`R/vcov_fit.R`, commit `23ad02df0`). Les scores du sandwich groupé lisent la
même vraisemblance. Un `betareg()` ordinaire garde sa variance analytique :
l'objet rendu est identique.

Quand l'information n'est pas définie positive au point d'arrêt (deux des six
ajustements, valeurs propres de -0,68 et -0,42 à diagonale unité), l'erreur
type, l'intervalle et la valeur p restent vides. L'avertissement de
non-convergence prend alors aussi la classe `spicy_undefined_stat` et la note
nomme la matrice hessienne non définie positive. Un `"CR1"` est refusé avec
ce motif.

Étalons. `numDeriv::hessian()` de la log-vraisemblance écrite à la main :
écart d'au plus 1,3e-5 sur les six ajustements. Contre `betareg()` en unités
ordinaires : 1,1e-5 au plus. Le même ajustement placé au même point en unités
de 1, de 1 000 et sur une année rend les mêmes cinq chiffres (0,16649). Sous
`hessian = TRUE`, une bêta ordinaire perdait ses erreurs types dès une unité
de 1 000 : elles sont justes à 1 000 et à 100 000.

Pesée. 95 lignes ajoutées dans `R/vcov_fit.R`, 39 retirées de
`R/regression_frame_mlogit_betareg.R`, dont les scores passent par le même
code. La note seule ne coûtait rien, mais elle laissait un rapport de 971
affiché à côté d'une distance annoncée de 2,52 erreurs types, elle-même
sous-estimée par la variance fausse.

Limites.

- Avec un revenu dans la partie précision, `betareg()` s'arrête sur
  « non-finite finite-difference value » : il n'y a pas d'ajustement à
  montrer. Candidat pour un signalement amont, avec la hessienne à pas fixe.
- Une variance non calculable sans gradient signalé (distance sous le
  seuil ou information que `solve()` refuse) laissait les cellules vides
  avec une raison fausse dans l'avertissement et rien dans la note. Fermé
  le même jour (`41039e3b3`) : dès que la variance d'un `betareg` contient
  une valeur manquante, la note de convergence nomme le problème et son
  remède (« The data may not identify every parameter: simplify the
  model. »). L'avertissement ajoute « SE, CI and p are left empty. »
  seulement quand la table a des lignes de coefficients.

## Références

- Kosmidis, I. et Zeileis, A. (2026), « Extended-support beta regression
  for [0, 1] responses », *Journal of the Royal Statistical Society
  Series C*, 75(1), 139-157, doi 10.1093/jrsssc/qlaf039.
