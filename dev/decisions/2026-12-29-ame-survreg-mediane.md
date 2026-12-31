# ADR 2026-12-29 : l'AME d'un `survreg()` porte sur le temps de survie médian

**Statut** : décidé par Amal le 29.12 (« si c'est les best décisions pro,
je valide », proposition 2). Les règles de détail (strates, tobit sur une
échelle logarithmique) sont prises sous délégation.

## Contexte

L'AME d'un `survival::survreg()` était la pente moyenne de
`predict(type = "response")`, soit exp(prédicteur linéaire) pour une
distribution en log. Pour un Weibull, cette quantité n'est ni la moyenne
ni la médiane du temps de survie : c'est son 63e centile. Pour un
log-normal ou un log-logistique, c'est la médiane. La note disait
seulement « average slope (dY/dX) », sans nommer Y.

Stata prend le temps de survie médian par défaut après `streg`, pour
`predict` comme pour `margins` : « median time: median survival time;
the default », « When no options are specified with predict, the
predicted median survival time is calculated for all models »
([ST] streg postestimation, Stata 19, lu dans le manuel en ligne).

## Décision

- L'AME porte sur le temps de survie médian prédit, pour toutes les
  distributions. La note le dit : « AME of a parametric survival model:
  computed on the median survival time. »
- Médianes, lp étant le prédicteur linéaire et σ l'échelle : Weibull
  exp(lp) (ln 2)^σ, exponentielle exp(lp) ln 2, Rayleigh
  exp(lp) (ln 2)^0,5, log-normale et log-logistique exp(lp), valeur
  extrême lp + σ ln(ln 2), gaussienne, logistique et t : lp.
- Avec `strata()`, chaque strate a son échelle. L'AME d'un facteur qui
  est aussi la strate est l'effet total sur la médiane : il compte le
  changement d'échelle. Un nombre placé dans `strata()` n'a pas de
  pente : la cellule reste vide, avec un avertissement
  (`spicy_undefined_stat`) qui demande de l'écrire `factor()`. Un nombre
  0/1 lu par `strata(factor(sexe))` garde sa ligne.
- Strates croisées, `strata(a, b)` : le contraste d'un facteur peut mener
  une observation à une strate absente des données, où la médiane n'est
  pas définie. Ce contraste reste vide, avec un avertissement et une note.
  Les autres contrastes du même facteur restent. Faire la moyenne sur les
  seules observations qui restent, comme marginaleffects le fait sans le
  dire, donnerait l'effet d'une autre population.
- Un `AER::tobit()` dont la distribution est en log (Weibull,
  exponentielle, log-normale, log-logistique) suit la même règle : AME
  sur la médiane de la variable latente, avec sa note. Les tobits
  gaussien, logistique et t ne changent pas. La méthode delta prend la
  variance de l'ajustement entière, échelle comprise.
- Les colonnes RMST et différence de risque ne changent pas.

## Étalons

Rejeu indépendant sur `lung`, formes fermées écrites à la main, delta
méthode à la main sur `vcov(fit)`, sans marginaleffects.

- Neuf distributions, `age + sex + ecog` : estimations à 3e-10 près,
  erreurs types à 2,6e-4 près (Weibull : `age` -3,2106001 (2,55978) dans
  le tableau, (2,5595) à la main ; `sex` 148,52685 (51,368)).
- Ajustement pondéré, `age * sex + I(age^2)`, `log(age)`, offset, échelle
  fixée : égaux au calcul à la main.
- Strates : facteur qui est aussi la strate, Weibull et valeur extrême,
  égaux au calcul à la main. Strate seule : `age` -4,958105 (2,516509)
  pour (2,51672) à la main.
- `"CR1"` par grappes : 3,157266 et 45,021099 pour 3,157435 et 45,021096
  à la main.
- Ce que la 0.14.1 affichait, `lung`, Weibull, `age + sex` : `age` -5,2978
  (3,0942), `sex` 169,4850 (61,7717).

## Relecture indépendante

Cinq défauts trouvés le 30.12 et un sixième en les corrigeant, tous
reproduits par exécution, puis couverts par un test qui échouait avant :

| Cas | Avant | Après et à la main |
|---|---|---|
| tobit de Weibull, erreur type d'un AME | 0,0026934 (variance de l'échelle oubliée) | 0,0027445 |
| le même avec `strata(gender)` | 0,02557 | 0,03339 |
| `sex + strata(factor(sex))` | ligne d'AME perdue | l'effet total |
| `strata(sexe, ecog)` avec une case vide | moyenne sur les lignes restantes, sans un mot | cellule vide, avertissement, note |
| tobit avec `offset()` | une ligne « offset » en trop | retirée |
| nombre 0/1 avec `strata(factor(sexe))` | ligne nommée d'après la strate | ligne de la variable |

## Pesée

Taille : 210 lignes nettes dans `R/` et 536 dans les tests. Les cas
trouvés à la relecture (strate absente des données, valeur au bord du
domaine) passent par la règle commune des AME non définis, écrite avec le
pas de la pente (`2026-12-29-ame-pas-de-la-pente.md`).

Les nombres publiés changent pour les distributions où la médiane n'est
pas exp(lp) : c'est l'objet de la décision, et NEWS le dit dans les
changements incompatibles. Sur `lung`, `age + sex`, de la 0.14.1 à
maintenant :

| distribution | âge | sexe |
|---|---|---|
| Weibull | -5,30 puis -4,02 | 165,15 puis 125,27 |
| exponentielle | -6,95 puis -4,82 | 219,97 puis 152,47 |
| Rayleigh | -3,87 puis -3,22 | 119,06 puis 99,13 |

La log-normale, la log-logistique, la gaussienne, la logistique, la t et
la valeur extrême ne bougent pas. Un ajustement avec offset oubliait
l'offset : -9,88 devient -4,35. Pour un tobit (censure à gauche à 100),
le Weibull passe de -1,24 à -0,97 pour l'âge et l'exponentielle de -1,50
à -1,04.

## Limites

- Un nombre dans `strata()` reste sans AME. marginaleffects rendrait le
  contraste entre ses deux valeurs, que le tableau n'affiche pas.
- La moyenne du temps de survie n'est pas offerte : elle n'existe pas
  pour toutes les distributions (log-logistique d'échelle supérieure
  à 1).

## Références

- StataCorp (2025), Stata 19 Survival Analysis Reference Manual,
  [ST] streg postestimation.
