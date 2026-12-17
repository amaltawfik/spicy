# ADR 2026-12-17 : l'offset dans le réajustement standardisé

**Statut** : écrit sous délégation le 17.12. À relire par Amal.

## Contexte

`table_regression(fit, standardized = "refit")` réajuste le modèle sur le
cadre du modèle, prédicteurs numériques centrés réduits. Un offset donné
par l'argument `offset =` vit dans la colonne `(offset)` de ce cadre. Le
réajustement ne le reprenait pas.

- `lm` et `glm` (Poisson, binomial, gaussien, `brglmFit`) : le modèle
  était réajusté sans offset. Les β affichés étaient ceux du modèle sans
  offset, sans aucun avertissement. Pour `lm`, la colonne `(offset)`
  était même centrée réduite par la boucle, puis ignorée.
- `lmer`, `glmer`, `glmmTMB` : l'expression de l'offset était évaluée
  dans le cadre du modèle, où sa variable n'existe pas. Le réajustement
  échouait et les β disparaissaient, avec un message qui parlait de
  fonctions dans la formule.

Les deux défauts sont déjà dans la 0.14.1 (source de `v0.14.1` chargée
par `pkgload::load_all()`, mêmes cellules fausses ou vides).

## Décisions

1. L'offset de l'argument est repris par valeur depuis la colonne
   `(offset)`, comme les poids. La colonne est retirée du cadre avant
   la boucle de centrage.
2. Quand la réponse est centrée réduite (`lm`, `lmer`, `glmmTMB`
   gaussien), l'offset est divisé par l'écart type qui a servi à réduire
   la réponse : (y − ȳ)/s = (Xb − ȳ)/s + o/s + e/s. Sinon (`glm` de
   toute famille, `glmer`, `glmmTMB` non gaussien) il est gardé tel
   quel. Un `glm` gaussien suit la règle des `glm` : la réponse garde
   son échelle, l'offset aussi.
3. L'offset écrit dans la formule (`+ offset(lexpo)`) ne change pas.
   Pour `lm` et `glm`, le réajustement échoue et le repli sur `posthoc`
   s'annonce par un avertissement. Les valeurs sont justes, puisque
   `posthoc` part des coefficients du modèle ajusté. Pour les modèles
   mixtes, les β restent absents avec un avertissement.

## Ce qui a été vérifié

Chaque cellule (classe, forme de l'offset, méthode) a été comparée à un
réajustement fait à la main. Après correction, toutes les cellules où
spicy affiche des β sont justes à 1e-6. Les méthodes algébriques
(`posthoc`, `basic`, `smart`, `pseudo`) étaient déjà justes : elles
partent des coefficients du modèle ajusté, qui tiennent compte de
l'offset. Pour `pseudo`, le prédicteur linéaire qui entre dans SD(Y*)
contient l'offset. Pour les modèles mixtes, toute autre méthode
retombe sur `refit` avec un avertissement et suit donc la même
correction.

`MASS::glm.nb()` n'a pas d'argument `offset` : seule la forme dans la
formule existe, avec repli `posthoc` juste. `svyglm` refuse
`standardized`. `nlme::lme` n'a pas d'offset.

## Ordonnée à l'origine

Les réajustements (`lm`, `glm`, mixtes) affichent l'ordonnée à
l'origine du modèle réajusté (`intercept_to_na = FALSE`, convention de
`effectsize::standardize_parameters(method = "refit")`). Les méthodes
algébriques la mettent à `NA`. Avec un offset, l'ordonnée affichée est
celle d'un offset nul : pour un Poisson, le log du taux par unité
d'exposition aux moyennes des prédicteurs. Pour un `lm`, elle n'est plus
proche de zéro, puisque o/s n'est pas centré. Rien n'est changé ici.

## Message des modèles mixtes

Quand l'offset d'un modèle mixte est écrit dans la formule, les β
restent absents et l'avertissement conseillait de construire la colonne
transformée à l'avance. Ce conseil ne sert à rien pour un offset :
`offset(lexpo)` sur une colonne déjà construite échoue aussi.
L'avertissement gagne une ligne quand le cadre du modèle a une colonne
`offset(...)` : « An offset written in the formula is not re-evaluated
either: give it through the `offset` argument of the fitting function. »
