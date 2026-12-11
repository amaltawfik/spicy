# ADR 2026-12-10 — ICC et R² de Nakagawa d'un modèle mixte avec offset

**Statut** : décidé sous délégation le 2026-12-10. Hors du plan de la
0.15 : c'est le défaut C.21 de `dev/points_ouverts_findings.md`, relevé
le 10.12 par l'agent du lot 20 et présent dans la 0.14.1.

## Contexte

Pour un modèle de comptage, l'ICC et le R² de Nakagawa prennent la
moyenne λ d'un modèle nul, sans prédicteur, pour calculer la variance de
la distribution. Trois défauts de la 0.14.1 tenaient à ce modèle nul et
un quatrième à la variance des effets fixes :

- Le nul gardait l'offset donné en argument (`offset =`) et le perdait
  quand il était écrit dans la formule. Le même modèle avait donc deux
  ICC.
- Avec l'offset dans le nul, λ est le taux pour une exposition de 1.
  L'ICC et le R² changent alors avec l'unité de l'exposition.
- Le nul se réajustait sur les données de l'appel. Quand un prédicteur
  avait des valeurs manquantes, il gardait les lignes que le modèle avait
  écartées. Quand ces données étaient hors de portée de la formule, la
  ligne ICC disparaissait sans message.
- La variance des effets fixes comptait l'offset.

## Décisions

1. **Le modèle nul s'ajuste sans l'offset**, quelle que soit la façon de
   l'écrire. λ est la moyenne du comptage, comme chez Nakagawa, Johnson
   et Schielzeth (2017, p. 5, éq. 5.8 et 5.9), et ne dépend plus de
   l'unité de l'exposition.
2. **La variance des effets fixes est celle de Xβ, sans l'offset.**
   Nakagawa et al. (2017, p. 2, éq. 2.6) la définissent comme la
   variance de la somme des produits coefficient × prédicteur, et
   l'offset n'a pas de coefficient.
3. **Familles calculées par performance.** Sous offset, spicy passe son
   propre modèle nul à `r2_nakagawa(null_model = )`, ce qui demande
   performance 0.12.1 au moins, déclaré dans la DESCRIPTION. Le modèle
   nul de performance garde l'offset. Avec un offset, les valeurs du
   tableau peuvent donc différer de celles de
   `performance::r2_nakagawa()`, et l'aide le dit.
4. **glmmTMB de Poisson** : le calcul natif lit la partie conditionnelle
   de l'ajustement et rend les valeurs du glmer équivalent. Un modèle à
   zéro-inflation reste sans R², comme dans la version publiée. La garde
   qui devait le refuser ne refusait rien (elle comptait trois éléments
   dans une formule à un seul côté) : le défaut restait caché tant que
   le calcul natif échouait.
5. **Le modèle nul s'ajuste sur les lignes du modèle**, prises dans
   `model.frame()`, avec ses poids. À défaut, il repasse par `update()`
   sur les données de l'appel, puis renonce. Une formule de
   zéro-inflation ou de dispersion écrite avec `.` est laissée telle
   quelle : c'est la lecture de performance, et la valeur publiée ne
   bouge pas.
6. **Un échec se dit.** Quand le modèle sans effets aléatoires du test
   de la note ne peut pas être ajusté, ou le modèle nul d'un R² sous
   offset, un avertissement classé le dit, une fois par tableau. Dans un
   tableau à plusieurs modèles il nomme les modèles concernés et garde
   chaque erreur distincte avec ses modèles.

## Écarté

- Garder l'offset dans le nul et documenter la dépendance à l'unité :
  un ICC qui change quand on compte l'exposition en dizaines n'est pas
  une mesure du modèle.
- Attendre un correctif de performance et d'insight. Le défaut y est le
  même, dans les deux écritures de l'offset. Pièce prête, rien d'envoyé :
  `dev/_source/2026-12-10/offsets/upstream_insight_offset_unit.R`.
- Compter l'offset dans la variance des effets fixes, comme la 0.14.1.

## Chiffres

Exécuté par moi sur `glmmTMB::Owls`, Poisson avec `(1 | Nest)`
(`dev/_source/2026-12-10/offsets/offsets_before.out` et
`offsets_after.out`) :

| Cas | 0.14.1 | main |
|---|---|---|
| glmer, `offset = log(BroodSize)` : ICC | 0,2994 | 0,5834 |
| glmer, `+ offset(log(BroodSize))` : ICC | 0,5834 | 0,5834 |
| glmer, R² marginal, argument puis formule | 0,3765 et 0,3234 | 0,1911 |
| glmer, R² conditionnel, argument puis formule | 0,5632 et 0,7181 | 0,6630 |
| glmmTMB, R² marginal, exposition ×1 et ×10 | 0,1082 et 0,0368 | 0,1911 et 0,1911 |
| glmer sans offset, 60 valeurs manquantes : ICC | 0,6013 | 0,6036 |
| même modèle : R² marginal et conditionnel | 0,2492 et 0,7006 | 0,2499 et 0,7027 |
| données hors de portée de la formule : ICC | ligne absente, sans message | 0,6249 |

Avec les valeurs manquantes, le main rend les valeurs de performance à
six décimales (0,603635, 0,249895 et 0,702685).

Exécuté par l'agent : avec l'offset dans le nul, l'ICC de performance
vaut 0,30, 0,78 et 0,10 pour l'exposition ×1, ×0,1 et ×10. Sans valeurs
manquantes, vingt modèles gardent l'ordonnée et la variance du nul
d'avant (écart 0). Un `lmer` avec offset rend le R² de performance à
6,7e-16.

## Taille

`R/regression_frame.R` +194/−20, `R/table_regression.R` +42/−26 (dont 26
lignes réindentées), `R/table_regression_mixed.R` +11/−2. Tests : +422
lignes dans trois fichiers. Le plus petit correctif, une ligne qui
retire l'offset du nul, ne traitait que le premier des quatre défauts.

## Vérification

Par l'agent : 41 fichiers de tests sans échec ni erreur, aucun cliché
modifié.

Par moi : la sonde ci-dessus sur la 0.14.1 et sur le main, et onze
fichiers de tests sur l'arbre fusionné (7 779 attentes, un processus R
par fichier, `CI=true`), sans échec ni cliché modifié.

Non vérifié : les modèles mixtes des vignettes et des exemples d'aide
sous le nouveau calcul, hors de la barrière.

Commits sur le main : `9be476e5`, `63ba846b`, `c02de796`, `a20641dd`,
`c702b0ed`, `c4579346`. Suite, les avertissements nommés : `1580eec4`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
