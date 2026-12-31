# ADR 2026-12-29 : `vcov = "CR0"` pour onze classes

**Statut** : validé par Amal le 29.12, d'abord pour `polr`, `clm`, `multinom`
et `mblogit`, puis pour les six classes qui n'avaient que `"CR1"`.
`AER::tobit` ajouté sous délégation, avec `survreg`. Lève la limite écrite
dans l'ADR du 27.12 sur HC0.

## Contexte

Onze classes ajustées par maximum de vraisemblance avaient la variance par
grappes `"CR1"` et refusaient `"CR0"`. Les deux ne diffèrent que du facteur
G / (G - 1), G étant le nombre de grappes. Depuis le lot 27, un `vglm`
offrait `"CR0"` : le même modèle l'avait par une classe et pas par sa
jumelle.

Le facteur G / (G - 1) est une correction de petit échantillon. Cameron et
Miller (2015, p. 324-325) écrivent l'estimateur sans facteur (leur équation
11), puis disent que l'une des corrections usuelles, « a simpler correction
that is also used by Stata for extensions to nonlinear models », multiplie
par G / (G - 1). `"CR0"` est donc l'équation 11 et `"CR1"` cette correction.
Le premier sert à comparer avec un logiciel qui n'applique pas de facteur,
survival par exemple.

## Décision

- `"CR0"` est ouvert pour `polr`, `clm`, `multinom`, `mblogit`, `survreg`,
  `AER::tobit`, `gam` et `bam`, `betareg`, `mlogit`, `zeroinfl` et `hurdle`.
- Le calcul est celui de CR1 sans son facteur : D M D, où D est la variance
  de l'ajustement et M la somme, sur les grappes, des produits croisés des
  scores sommés par grappe. Poids et offset sont comptés.
- L'AME suit par la méthode delta sur la même matrice. L'inférence reste un
  test z, comme sous CR1.
- Restent refusés, avec leur motif : `"CR2"` et `"CR3"` (levier non défini
  pour ces modèles), `"CR1S"` (l'échelle d'une régression linéaire) et les
  `"HC"` que la classe n'avait pas.
- Un `zeroinfl` ou un `hurdle` à loi binomiale négative reste refusé sous
  toute variance par grappes. Le sandwich disponible laisse le score de
  theta hors du calcul, et l'écart est grand (étalons ci-dessous).
- Scores d'un `survreg` : spicy forme les siens dès qu'il y a des poids ou
  des strates. Ceux de `sandwich::estfun()` comptent mal les poids dans le
  score de l'échelle, et ne séparent pas les échelles des strates.
- Pour `glm.nb()` et `gam(family = nb())`, la variance robuste est celle du
  GLM telle que sandwich la calcule : theta tenu, information attendue. Un
  `glmmTMB` nbinom2 prend le sandwich du vecteur entier avec l'information
  observée. Les deux tableaux diffèrent donc, et aucun texte n'attribue
  l'écart à theta. Sur 300 lignes et 25 grappes simulées
  (`probit_info.R`), l'erreur type d'une pente vaut 0,0762 pour `glm.nb()`
  et 0,0796 pour `glmmTMB`. Avec l'information observée et theta tenu, elle
  vaut 0,0799 : le passage de l'information attendue à l'information observée
  fait l'écart, theta presque rien. Un probit, qui n'a pas de theta, passe de
  même de 0,0763 à 0,0775.

## Étalons

Rejoués le 30.12 sur l'arbre qui réunit les lots. Sandwich écrit à la main :
log-vraisemblance par ligne vérifiée contre `logLik()`, scores sommés par
grappe, D = `vcov(fit)`.

Erreurs types sous CR0, écart relatif maximal du tableau au calcul à la main
(`replay32.R`, 600 lignes, 30 grappes) :

| Classe | Écart |
|---|---|
| `polr` (pondéré) | 2,7e-11 (6,2e-11) |
| `clm` (avec `scale`) | 2,2e-11 (7,5e-10) |
| `multinom` | 7,3e-9 |
| `mblogit` | 2,6e-9 |
| `mlogit` | 8,1e-9 |
| `betareg` | 3,7e-11 |
| `zeroinfl` de Poisson | 6,8e-11 |
| `hurdle` de Poisson | 7,7e-11 |
| `survreg` de Weibull | 2,3e-10 |
| `tobit` | 2,6e-11 |
| `gam` de Poisson, termes paramétriques | 1,3e-12 |

- Pour toutes ces classes, le rapport des erreurs types CR1 / CR0 vaut
  1,0170952554 sur chaque ligne, la racine de 30 / 29. Celui des AME vaut
  l'inverse.
- `survreg` : la variance robuste de survival avec `cluster(g)` donne les
  erreurs types du calcul à la main sous CR0 (0,057094089, 0,033056617,
  0,064100784).
- Valeurs p sous CR0 : égales à 2 Φ(-|z|) sur un `polr`.
- `survreg` pondéré (`wsurv_cr.R`, 227 lignes, 18 grappes, quatre jeux de
  poids) : tableau CR1 = calcul à la main = variance de survival fois
  G / (G - 1), tableau CR0 = calcul à la main. Doubler tous les poids ne
  change rien (0,399761, 0,0061424, 0,114384), alors que
  `sandwich::vcovCL()` rend 0,39293, 0,00597189 et 0,109786.
- `survreg` à strates (`strata_cr.R`) : quatre cas, tableau égal au calcul à
  la main sous CR1 et sous CR0.
- `tobit` pondéré (20 grappes) : 0,151347 et 0,0579669 sous CR0, 0,155279 et
  0,0594728 sous CR1, dans le tableau comme à la main. Sans strate ni poids,
  la variance robuste de survival donne les mêmes erreurs types que CR0.
- Refus de la binomiale négative à excès de zéros (`zinb_cr.R`) : erreur
  type de la constante 0,168 par le sandwich du vecteur entier pour 0,345
  theta tenu, ce que rend `sandwich::vcovCL()`. Pour un `hurdle` : 0,194
  pour 0,491.

Défaut publié par la 0.14.1, corrigé par le lot : sous `"CR1"`, un `survreg`
pondéré avait des erreurs types fausses de quelques pour cent (0,127249 pour
0,135114 sur le sexe), et elles changeaient quand tous les poids étaient
doublés. Seul `survreg` est touché : la 0.14.1 refusait CR0 et CR1 à un
`tobit`.

Mesuré par le lot sur son état final, contre un sandwich à scores
numériques écrit à la main : au plus 4e-10 pour `polr`, `clm` (échelle et
effets nominaux compris) et `multinom`, 7e-11 pour `mblogit`, 1e-10 pour
`betareg` en maximum de vraisemblance et en version corrigée du biais, 1e-3
en version réduisant le biais, 3e-8 pour `mlogit` (2e-6 pondéré), 1e-9 pour
`zeroinfl` et 1e-10 pour `hurdle` de Poisson, 3e-9 pour un `gam` gaussien,
1e-10 pour un `tobit` simple et 1e-3 avec strates et poids. Le rapport
CR1 / CR0 est testé pour les onze classes, dans le tableau, sur les AME
(sauf `mlogit`, dont l'AME est arrivé après) et dans le test emboîté.

`sandwich::vcovCL(cadjust = FALSE)` ne sert pas d'étalon pour un `polr`
pondéré, un `polr` ou un `clm` à offset, un `multinom` pondéré, un `clm` à
échelle ou à effets nominaux, un `mblogit`, un `survreg` pondéré ou stratifié
et un `gam` gaussien : ses scores y sont incomplets.

## Pesée

58 lignes nettes dans `R/` (237 ajoutées, 179 retirées), dont la moitié dans
l'aide, et 795 dans les tests. Aucune fonction de calcul nouvelle : la
variante sans facteur est un argument de celle qui existait. Un `survreg`
passe par les scores de spicy, qui remplacent un appel à sandwich.

## Limites

- `gam` à termes lissés : seul le rapport CR1 / CR0 a été vérifié par moi.
  `gam` n'a pas de `"HC0"`.
- Binomiale négative à excès de zéros : refusée, faute du score de theta.
- Une réponse de `betareg` qui contient 0 ou 1 (régression bêta à support
  étendu) n'a pas de scores dans betareg 3.2-6. spicy les dérive
  numériquement de la log-densité de chaque ligne et forme le même
  sandwich (fiche du 30.12 sur le support étendu). `"CR0"` et `"CR1"` y
  sont donc ouverts.

## Références

- Cameron et Miller (2015), *Journal of Human Resources* 50(2), p. 324-325 :
  l'estimateur sans facteur et la correction G / (G - 1).
- Aide de `sandwich::vcovCL()` (3.1-3), argument `cadjust`.
