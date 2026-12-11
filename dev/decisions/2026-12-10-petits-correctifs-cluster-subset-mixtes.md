# ADR 2026-12-10 — Petits correctifs : `cluster` en vecteur, `subset`, polr pondéré, tests des effets aléatoires

**Statut** : décidé sous délégation le 2026-12-10 (« gère tout » pour
les défauts vus en passant). Ce sont les points C.3, C.9, C.11, C.16,
C.24 et C.26 de `dev/points_ouverts_findings.md`. Tous sauf C.11
existent dans la 0.14.1.

## Décisions

1. **`cluster` en vecteur** (C.24). `cluster = df$region` était refusé
   dès que le modèle avait écarté une ligne pour valeur manquante,
   alors que c'est la forme que l'aide donne en exemple. Un vecteur qui
   a une valeur par ligne des données est maintenant aligné sur les
   lignes gardées, celles que `na.action` ne liste pas. La condition est
   stricte : la longueur vaut exactement les lignes gardées plus les
   lignes écartées, et l'appel n'a pas de `subset`. Toute autre longueur
   reste refusée, et le message dit de donner le nom de la colonne.
   mlogit est exclu : son `cluster` a une valeur par situation de choix
   et ses lignes écartées sont celles du format long.
2. **polr et nom de colonne.** `cluster = "id"` était refusé pour un
   polr dont les poids non entiers somment au nombre de lignes à
   l'arrondi près (117,00000000000001). Les lignes d'un polr se comptent
   maintenant sur ses valeurs ajustées et non par `nobs()`, qui rend la
   somme des poids.
3. **polr à poids de fréquence** (C.3). Une variance robuste par grappes
   y est refusée, avec la raison et deux recours : développer les
   données, ou `vcov = "classical"`. Le message accusait la longueur de
   `cluster`. La variance groupée corrigée du facteur lignes sur somme
   des poids, avec les données développées pour étalon, serait une
   fonctionnalité : à proposer à Amal.
4. **Ajustements sur plan d'enquête.** Ils ignorent `cluster` avec un
   avertissement, quelle que soit sa longueur. Un svyolr était refusé
   pour la longueur, que le contrôle comparait à la somme des poids.
5. **RMST et différence de risque sous `subset =`** (C.26). Les colonnes
   refusaient le modèle. Elles appliquent maintenant le `subset` de
   l'appel aux données retrouvées, évalué comme le fait `model.frame()`.
   Un `subset` qui ne peut pas être évalué là où le tableau se construit
   est refusé, et le message dit d'ajuster sur les données déjà
   filtrées.
6. **Valeurs de départ sous `partial_chi2`** (C.11, fonctionnalité de la
   0.15). Les réajustements sans un terme restreignent `init` ou `start`
   aux coefficients gardés. Quand la restriction n'est pas sûre, le
   réajustement part de ses valeurs par défaut.
7. **`re_test = "lrt"` et `(0 + x | g)`** (C.9). Le seul terme d'une
   barre suit le chemin de `(1 | g)` : retirer ce terme revient à retirer
   la barre. Seule dans le modèle, la barre donnait une ligne vide et un
   avertissement.
8. **Groupement numérique emboîté** (C.16). L'avertissement « numerical
   expression has 720 elements » vient de `getME(fit, "mmList")` de lme4,
   qui évalue `cl:sc` sur des nombres pour compter des niveaux. Seul cet
   avertissement est neutralisé, autour de cet appel.

## Écarté

- Pour `cluster` et pour `subset`, corriger seulement le message. Les
  deux cas ont une réponse sûre que le tableau peut calculer.
- Aligner un vecteur `cluster` sous `subset` : les lignes écartées par
  `subset` ne sont pas dans `na.action`, et un alignement deviné donnerait
  une variance fausse.
- Un `suppressWarnings()` large autour de l'appel de lme4.

## Chiffres

Exécuté par les agents des deux lots, pas par moi :

- `cluster` aligné : erreurs types égales à celles du nom de colonne
  (écart 0) pour lm, glm, coxph, survreg, clm, multinom, ivreg, lmer,
  polr, betareg, zeroinfl, hurdle et glmmTMB.
- `(0 + x | g)` seul : χ² de 127,1386 pour un lmer REML contre gls,
  126,2127 pour un lmer ML contre lm et 7,342589 pour un glmer contre
  glm, égaux à la différence des `logLik()` faite à la main. Valeur p au
  bord, la moitié de celle d'un χ² à 1 ddl.
- Groupement numérique : tableau identique à celui des mêmes colonnes en
  facteurs.

## Taille

Petits correctifs : `R/` +237/−25 dans cinq fichiers, tests +449/−11.
Suite des modèles mixtes, avertissements nommés compris : `R/` +99/−25,
tests +102/−11.

## Vérification

Par les agents : une cinquantaine de fichiers de tests sans échec. Le
cliché `registry_vcov.md` change sur un point : svyolr quitte la liste
des erreurs de longueur et rejoint l'avertissement d'argument ignoré.

Par moi : lecture des diffs de `R/`, et treize fichiers de tests sur
l'arbre fusionné (3 572 attentes, un processus R par fichier,
`CI=true`), sans échec ni cliché modifié.

Signalements amont possibles, rien d'envoyé : `lme4:::mmList.formula()`
sous un groupement numérique emboîté
(`dev/_source/2026-12-10/upstream_lme4_mmList/`), et `sandwich::vcovCL()`
sur un polr à poids de fréquence (point C.3, source pas encore lue).

Commits sur le main : `c84d6266`, `c8db704c`, `f5d5b036`, `3d5438ef`,
`1c2d2e60`, `01b4b577`, `abbfb1f7`, et l'aide de `cluster` dans
`5fc67c2a`.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
