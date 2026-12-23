# ADR 2026-12-23 : les sous-classes refusées, sous `fallback`

**Statut** : point 2 de la liste du 23.12, approuvé par Amal. Complète
l'ADR du 2026-12-18 (`2026-12-18-sous-classes-liste-blanche.md`).

## Contexte

Une classe placée devant une classe que spicy tabule est refusée, parce que
le tableau de la classe mère décrirait un autre modèle. Le refus tenait
aussi sous `fallback`, alors que `fallback` ne lit pas le modèle comme sa
mère : il recopie la sortie de `broom::tidy()` ou de
`parameters::model_parameters()` et le dit dans la note. Un `clogit()` ou
un `gamlss()` n'avait donc aucun tableau, et un `loess()` en avait un.

## Décision

`fallback` construit une sous-classe refusée dans deux cas :

- spicy ne connaît pas la classe. L'utilisateur choisit l'outil, la note le
  nomme ;
- la classe est refusée par son nom et l'outil rend les nombres de son
  `summary()`. La liste est `.FALLBACK_SUBCLASSES`
  (`R/regression_frame_fallback.R`), avec les outils admis pour chacune. Le
  message du refus nomme la valeur de `fallback` à donner.

Les autres classes refusées par leur nom le restent. Leur message donne un
ajustement pris en charge du même modèle, ou bien aucun outil ne les lit
correctement.

## Preuve

Comparaison exécutée le 23.12 (broom 1.0, parameters 0.32.0, R 4.6.2),
classe par classe : estimation, erreur type et p contre `summary()`,
intervalle contre le test (z ou t, avec les mêmes degrés de liberté), n
contre le nombre de lignes, AIC contre la vraisemblance du modèle.

| Classe | Admis | Écarté |
|---|---|---|
| `clogit`, `bracl`, `gnm`, `svysurvreg` | broom, parameters | |
| `blmerMod`, `bglmerMod` | parameters | broom : pas de méthode |
| `brmultinom`, `gamlss`, `nlme`, `gnls`, `nlrob`, `scam` | parameters | broom : pas de méthode |
| `mclogit`, `mmclogit` | parameters | broom : intervalle t, test z |
| `svyivreg` | parameters | broom : intervalle z, test t |
| `coxph.penal` (`pspline()`, `frailty()` non creuse) | broom | parameters : partie non linéaire testée sur 1 degré de liberté |

Refusées dans tous les cas, faute d'un outil juste :

- `bayesglm` : l'intervalle des deux outils profile la vraisemblance sans
  l'a priori. Sur des données séparées, celles pour lesquelles on emploie
  `bayesglm()`, broom s'arrête (« profiling has found a better solution ») ;
- `mmblogit` : les deux outils donnent un intervalle t pour un test z ;
- `lm.beta` : coefficient standardisé testé avec l'erreur type brute ;
- `lmp` : la colonne `Iter` lue comme une erreur type ;
- `segmented` : une ligne à 0 pour le point de rupture ;
- `coxph` à plusieurs états : erreur type non robuste chez broom, p d'un
  autre test chez parameters ;
- `survreg` avec `pspline()` : les lignes de la base ;
- `selection` tobit-5 : les deux constantes confondues.

Trois lignes du bas du tableau étaient fausses pour ces classes et sont
corrigées : n d'un modèle de Cox (`nobs()` compte les événements, 83 au
lieu de 248 pour le `clogit()` de `infert`), n de `brmultinom()` et de
`bracl()` (une ligne par catégorie, 567 au lieu de 189 ; avec des poids,
les lignes des données), AIC, BIC et
log-vraisemblance de `nlrob()` (hérités de `nls`, retirés : un M-estimateur
n'a pas de vraisemblance).

Trois autres points corrigés à la relecture : l'erreur type robuste d'un
`clogit()` à grappes (broom la donne dans une colonne à part et laisse
l'erreur type du modèle à côté du test robuste), le nom de catégorie écrit
deux fois sur les lignes de `bracl()`, et les messages, étiquettes et
comparaisons de modèles, qui nomment la classe du modèle et non l'objet
interne de spicy.

## Limites

- `parameters` ne lit pas un `mclogit()` à effets aléatoires dont la
  réponse contient `interaction()`. L'erreur de parameters est affichée.
- L'intervalle de `nlme()` est celui de `nlme::intervals()`, qui prend
  l'erreur type du maximum de vraisemblance sans la correction de
  `summary()` : 1,95 erreur type au lieu de 2,00 sur l'exemple mesuré.
- L'intervalle de `gnm()` est celui de la vraisemblance profilée chez les
  deux outils, à côté d'un test z : il n'est pas symétrique.
- `table_regression_outcomes()` refuse `fallback` : ses lignes sont les
  termes des modèles, qu'un outil externe ne rend pas de façon uniforme.
- La liste suit les versions du jour. Un test par outil et par famille de
  classes compare la table à `summary()`
  (`tests/testthat/test-regression_fallback.R`). Les classes dont le
  package n'est pas une dépendance (blme, gamlss, gnm, mclogit, scam) n'ont
  pas de test : les refaire à la main avant de changer la liste.
