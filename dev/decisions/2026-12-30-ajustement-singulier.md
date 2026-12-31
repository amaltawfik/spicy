# ADR 2026-12-30 : quand un ajustement mixte est dit singulier

**Statut** : décidé sous délégation le 30.12. Corrige un défaut publié par la
0.14.1.

## Contexte

Un tableau dit qu'un ajustement mixte est singulier, avec un avertissement et
une phrase de note, et n'affiche alors ni erreurs types ni intervalles pour
les effets aléatoires. Pour lme4, le verdict vient de `isSingular()`. glmmTMB,
nlme et ordinal n'ont pas d'équivalent : spicy lisait le déterminant de chaque
bloc de covariance rapporté à la variance résiduelle et disait singulier un
bloc dont le déterminant passait sous 1e-5.

Le déterminant est le produit des valeurs propres. Il rapetisse avec le nombre
d'effets du bloc, quel que soit l'état de l'ajustement. Avec des variances à
0,3 de la variance résiduelle, dix effets suffisent pour passer sous 1e-5.

Mesuré sur la 0.14.1, trois ajustements glmmTMB convergés, à hessienne définie
positive :

| Terme aléatoire | Déterminant | Plus petite valeur propre | Tableau |
|---|---|---|---|
| `ar1(0 + t \| g)`, 20 temps | 9,4e-21 | 0,033 | « Singular fit » |
| `(0 + h \| g)`, facteur à 6 modalités | 6,4e-6 | 0,058 | « Singular fit » |
| `rr(0 + h \| g, 2)`, rang réduit demandé | 2,7e-72 | 0 | « Singular fit » |

## Décision

- Un bloc est singulier quand sa plus petite valeur propre, rapportée à la
  variance résiduelle, passe sous 1e-5. C'est la définition de lme4 :
  « variances of one or more linear combinations of effects are (close to)
  zero » (`?isSingular`, lme4 2.1.0). Une variance nulle et une corrélation de
  ±1 y répondent toutes deux.
- Le bloc se lit pour des prédicteurs standardisés. Dans l'unité des
  données, la pente d'un revenu en francs a une variance proche de 0, et
  celle d'une année civile une corrélation proche de -1 avec la constante :
  des ajustements sains de `lme()`, `glmmTMB()` et `clmm()` étaient dits
  singuliers et perdaient les erreurs types de leurs effets aléatoires. Le
  plan Z du terme est centré, réduit et rendu orthogonal par son facteur
  triangulaire R (décomposition QR de Z / √n), et le verdict se lit sur
  R V R'.
- Les effets qu'une structure garde indépendants (`pdDiag()`, `diag()`) se
  lisent un par un : chaque variance multipliée par la moyenne des carrés
  de sa colonne.
- Pour un bloc d'un seul effet sans unité (une constante, des
  indicatrices), rien ne change : même quantité, même seuil.
- Structures de glmmTMB dont les corrélations viennent de distances (`ou`,
  `exp`, `gau`, `mat`) ou d'une matrice donnée (`propto`, `equalto`) : seule
  la variance compte, comme pour le rang réduit (`rr`). Deux points proches
  y sont très corrélés par construction, et le rang réduit est voulu.
- Une seule fonction, `.re_block_singular()`, pour glmmTMB, `lme()` et
  `clmm()`. Une seule mise à l'échelle, `.re_standardized()`.
- Pour lme4 le verdict reste celui de `isSingular()`.

## Pesée

Une dizaine de lignes à la place de trois appels à `det()`. L'autre voie,
garder le déterminant avec un seuil qui dépend de la taille du bloc, n'a pas
de référence et ne règle pas le rang réduit.

La lecture sur prédicteurs standardisés ajoute 123 lignes nettes dans `R/`
(quatre fichiers) et 150 dans les tests. Sans elle, le verdict d'un même
modèle changeait avec l'unité d'un prédicteur, ce qu'aucun lecteur du
tableau ne peut deviner.

## Limites

- Le verdict d'un ajustement lme4 est celui de `isSingular()`, qui se lit
  dans l'unité des données.
- `performance::check_singularity()` garde le déterminant, sur l'échelle
  absolue des variances : les deux verdicts peuvent différer.
