# ADR 2026-12-26 : titre d'un modèle ordinal cumulatif selon ses effets

**Statut** : choix délégué par Amal le 26.12.

## Contexte

Le titre d'un modèle ordinal cumulatif nomme son lien et, entre
parenthèses, la contrainte qu'il pose sur les effets : « Cumulative logit
regression (proportional odds) ». Dès qu'un effet était libéré de cette
contrainte, par `nominal =` d'`ordinal::clm()` ou par `parallel =` de
`VGAM::cumulative()`, le titre disait « partial proportional odds », y
compris quand tous les effets étaient libérés. Un `clm(nominal = ~1)`, qui
ne libère que les seuils, recevait ce titre aussi.

## Décision

Trois titres, selon le nombre d'effets communs à tous les seuils.

- Tous : « (proportional odds) ».
- Une partie : « (partial proportional odds) ».
- Aucun : « (non-proportional odds) », en français « (cotes non
  proportionnelles) ».

Les autres liens suivent la même série avec leur propre contrainte :
« proportional hazards » pour le log-log complémentaire, « parallel
slopes » pour le probit, le log-log et le cauchit. Sans effet commun, ils
donnent « non-proportional hazards » et « non-parallel slopes », en
français « risques non proportionnels » et « pentes inégales ».

Un `clm(nominal = ~1)` n'a aucun effet non proportionnel et garde
« (proportional odds) ». Les titres des familles `acat()`, `sratio()` et
`cratio()` de VGAM ne disent rien de la proportionnalité et restent tels
quels.

## Fondement

Agresti (2010) distingue les trois modèles. Passages lus dans l'ouvrage.

- Section 3.6.6, p. 79 : « using a more general model such as the
  nonproportional odds model (3.14) or the partial proportional odds model
  (3.15) ».
- Section 3.6.4, p. 77 : le modèle de Peterson et Harrell (1990) « falls
  between the proportional odds version of the cumulative logit model and
  the more general model (3.14) ».
- Annexe, p. 353, à propos de `VGAM::cumulative` : « with proportional odds
  or partial proportional odds or nonproportional odds ».

## Pesée

- Trait d'union. Agresti écrit « nonproportional ». Le tableau a déjà un
  bloc « Non-proportional effects » et le titre garde la même graphie.
- « Generalized ordered logit » (Long et Freese 2014, section 7.16.2)
  nomme le même modèle. Écarté : le terme vient de la commande `gologit2`
  de Stata et sortirait de la série des trois titres.
- Taille : 38 lignes nettes de `R/`, aide comprise.

## Vérification

Exécuté le 26.12 : `clm` dans les trois cas pour les liens logit, probit et
log-log complémentaire, `clm(nominal = ~1)`, `vglm(cumulative())` avec
`parallel = TRUE`, `FALSE ~ z` et `FALSE`, en anglais et en français.

## Limites

Les termes français des liens autres que logit (« risques non
proportionnels », « pentes inégales ») restent à relire.

## Références

- Agresti, A. (2010). *Analysis of Ordinal Categorical Data* (2e éd.).
  Wiley.
- Long, J. S. et Freese, J. (2014). *Regression Models for Categorical
  Dependent Variables Using Stata* (3e éd.). Stata Press.
- Peterson, B. et Harrell, F. E. (1990). Partial proportional odds models
  for ordinal response variables. *Applied Statistics*, 39(2), 205-217.
