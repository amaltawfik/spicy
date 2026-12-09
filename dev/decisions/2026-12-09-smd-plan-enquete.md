# ADR 2026-12-09 — SMD sous plan d'enquête

**Statut** : décidé sous délégation le 2026-12-09. Point 21 de la liste
des améliorations que la 0.15 doit contenir (Amal, le 09.12 : « on va
faire le 1 à 24 pour 0.15 »).

## Contexte

`table_continuous()` et `table_categorical()` ont `smd` depuis la
0.14.0. Leurs jumelles `_svy` ne l'avaient pas : `smd = TRUE` y donnait
l'erreur brute de R sur un argument inutilisé, et l'aide de
`table_continuous_svy()` écartait le SMD faute de variance de plan
établie. Cette raison ne tenait pas. Le SMD de spicy n'a ni intervalle
ni p (décision 29-A) : il lui faut une moyenne, une variance et des
proportions, que le plan estime.

## Décisions

- **Variable continue.** La moyenne et la variance de chaque domaine
  sont celles de `survey::svymean()` et de `survey::svyvar()`, donc le M
  et le carré du SD que le tableau affiche. C'est la convention de
  `tableone::svyCreateTableOne(smd = TRUE)`, retrouvée sur le plan
  sochealth des tests : 0,126975324115852 en valeur absolue pour l'IMC
  (tableone 0.13.2).
- **Autre convention, écartée.** Austin et Stuart (2015, p. 3666, relu
  sur le PDF le 09.12) pondèrent la variance par Σw / ((Σw)² − Σw²).
  `cobalt::col_w_smd(s.weights = )` les suit et donne 0,126957833439516
  sur les mêmes données : l'écart apparaît au cinquième chiffre
  significatif. La convention de tableone est retenue parce que le SMD
  se recalcule alors à la main à partir des cellules M et SD du tableau,
  et que ce SD est celui que survey estime. L'aide cite la formule
  d'Austin et Stuart et dit où les deux valeurs se séparent.
- **Variable catégorielle.** Les proportions du plan dans chaque
  domaine, passées aux noyaux existants : forme de Bernoulli pour deux
  catégories (signée), forme de Yang et Dalton pour trois ou plus (non
  signée). Un profil de proportions ne dépend pas de l'échelle des
  poids. La valeur est donc celle de `table_categorical(weights = )` et
  celle de tableone.
- **Estimation ponctuelle.** Les strates et les grappes ne changent pas
  le SMD, les poids si.
- **Règles reprises des tableaux de base.** Deux groupes exactement dans
  `by`, sinon refus. Le groupe « (Missing) » s'affiche et n'entre pas
  dans le calcul. Un groupe sans donnée laisse la cellule indéfinie. Une
  distance infinie donne une cellule indéfinie et un avertissement.
- **`effect_size_digits = 2`** dans les deux jumelles, comme dans les
  tableaux de base.
- **Sortie `"long"`.** Avec `by`, deux colonnes de plus, `smd_type` et
  `smd_value`, à `NA` sans `smd = TRUE`, comme dans les tableaux de
  base.

## Ce qui reste

- `glance()` et `tidy()` des jumelles ne donnent pas le SMD, alors que
  le `glance()` des tableaux de base le donne. Écart relevé par l'agent
  du lot, non vérifié par moi. À reprendre si un utilisateur le demande.

## Vérification

Barrière du 2026-12-09 sur `bd2ba850`, arbre inchangé du début à la fin.

- Suite complète : 8 117 blocs, 56 602 attentes, 0 échec, 0 erreur, 105
  blocs sautés. Les trois fichiers de rendu et les onze fichiers lancés
  hors CI pour Stan : 0 échec, 0 erreur.
- Check sans les packages suggérés (`_R_CHECK_DEPENDS_ONLY_`) : 0 erreur,
  0 avertissement, 0 note.
- Check fidèle à CRAN (`NOT_CRAN = "false"`, contrôles distants,
  manuel) : 0 erreur, 0 avertissement, 2 notes, sans lien avec ce lot.
  L'identifiant ROR est dit « possibly invalid » alors que le registre
  le rend actif, comme aux barrières précédentes. L'exemple de
  `code_book()` a pris 5,44 s pour un seuil de 5 s (voir l'ADR du
  codebook du même jour).
- pkgdown, orthographe, sentinelle ASCII et air : rien à signaler.
