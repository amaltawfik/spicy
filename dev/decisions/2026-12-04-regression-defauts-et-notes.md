# ADR 2026-12-04 : tableau de régression, paramètre auxiliaire par défaut, poids et offset dans la note, AME des modèles mixtes

**Statut** : décidé le 2026-12-04, mis en œuvre le 2026-12-05. Décisions prises sous délégation (consigne d'Amal du 2026-12-04 : prendre les meilleures décisions « en mode expert », pour un package de référence sur quinze ans). Amal ne les a pas commentées une à une. Les points 1, 2 et 4 viennent des propositions 2 à 4 du banc d'essai du 2026-11-21 (`dev/_source/2026-11-21/benchmark/synthese.md`), les points 6 et 7 de l'inventaire des points ouverts du 2026-12-04.

## Contexte

Le banc d'essai contre gtsummary et modelsummary avait relevé trois manques du tableau de régression : le paramètre auxiliaire d'un modèle n'était pas affiché par défaut et son traitement variait d'une classe à l'autre, la note ne nommait les poids que pour un `lm` et jamais l'offset, et le refus d'une variance robuste pour un `rlm` ne disait pas pourquoi. S'y ajoutent la définition de l'AME d'un modèle mixte, que la note taisait, et deux défauts de l'inventaire.

## Décisions

1. **Le paramètre de dispersion ou de précision qu'un modèle estime est une ligne du tableau par défaut.** `theta` pour une binomiale négative NB2, `delta` pour une NB1, `phi` pour une régression bêta à précision constante, `sigma` pour un tobit gaussien. La ligne suit les effectifs (`nobs`, `weighted_nobs`, `n_groups`) et précède les mesures d'ajustement. Un `glm.nb` n'affichait pas θ alors que la note d'un `survreg` donnait son échelle : le lecteur ne pouvait pas reconstituer la variance du modèle depuis le tableau.

   - `alpha` (1/θ) reste sur demande, comme le σ̂ des autres classes. Le σ̂ d'un `lm` n'est pas un paramètre que ses tableaux rapportent, et l'échelle d'un `survreg` est déjà dite par la note.
   - Un paramètre fixé dans l'appel (`negative.binomial(2)`, `nb(theta = 2)`) n'est pas une estimation et n'a pas de ligne.
   - Tobit logistique : `sigma` y reste sur demande. Sa valeur est l'échelle de la loi logistique, pas un écart-type, et la ligne « σ̂ » sans autre mot se lirait mal.
   - Quand un modèle du tableau a des covariables de dispersion (`dispformula`), la validation refuse le jeton pour tout le tableau. La ligne sort alors du défaut au lieu de lever une erreur. La demande explicite garde son refus.
   - La phrase de test de la binomiale négative mixte garde « (θ = …) ».
   - Mise en œuvre : la colonne `fit_stats_default` du registre (neuf cellules, deux prédicats nommés ajoutés), lue par `.default_dispersion_tokens()`. Aucun jeton nouveau.
   - Sortie publiée qui change : « Breaking changes » dans NEWS.

2. **La note nomme les poids et l'offset d'un modèle, tels que l'appel les écrit.** « Weights: w. Offset: log(t). » (« Pondération : w. Décalage (offset) : log(t). »), dans le paragraphe qui dit ce que le tableau montre, après la phrase du plan d'enquête. Les poids et l'offset changent ce que les coefficients estiment, et seul le libellé « classical (WLS) » d'un `lm` le laissait deviner.

   - L'expression est celle de l'appel, allégée du nom du jeu de données : `d$w` et `d[["w"]]` se lisent `w`, une formule `~w` perd son tilde, `1/v` reste `1/v`.
   - Des poids tous égaux ne donnent pas de phrase : ils ne changent pas l'ajustement.
   - Les poids d'un plan d'enquête restent dans la phrase du plan. L'argument `weights` de `lme()` et de `gls()` est une fonction de variance, pas des poids : pas de phrase.
   - Un appel construit par `do.call()` ou `rlang::inject()` contient les valeurs et non une expression. La note dit alors « Weighted fit. » ou « Fit with an offset. ». Sans cela, à côté d'un modèle qui dit « Weights: w. », le lecteur conclurait que celui-ci n'est pas pondéré.
   - Un `brmsfit` écrit ses poids dans la formule (`y | weights(w) ~ x`) : ils y sont lus. Une formule que le code ne sait pas parcourir donne « Weighted fit. ».
   - L'offset est celui de la partie conditionnelle du modèle. Les termes `offset()` de la formule et l'argument `offset =` s'ajoutent (« log(t) + log(k) »). L'offset d'une partie zéro n'est pas dit.
   - `insight::find_weights()` et `find_offset()` ne servent pas : ils rendent le nom des variables, pas l'expression (`t` pour `log(t)`).
   - Les criblages (`table_regression_uv()`, `table_regression_outcomes()`) n'ont pas d'argument de poids : rien à y dire.

3. **L'échelle d'un `survreg` s'imprime une fois.** Quand la ligne `sigma` est montrée, la note s'arrête à la distribution (« Distribution: Weibull. »).

4. **Le refus d'une variance pour un `rlm` dit pourquoi, par famille d'estimateurs.** Trois motifs, chacun vérifié dans le code des packages :

   - `HC*` : sandwich construit ces estimateurs pour un `rlm` à partir de sa fonction psi et prend les leviers de HC2 à HC5 dans la dernière étape des moindres carrés repondérés. spicy ne les a pas validés pour un M-estimateur.
   - `CR*` : clubSandwich n'a pas de méthode `rlm` et calculerait la variance groupée d'un ajustement par moindres carrés.
   - bootstrap et jackknife : les rééchantillonneurs de spicy réajustent par moindres carrés, pas par le M-estimateur.

   Le message ne dit pas que ces estimateurs sont invalides. HC0 d'un `rlm` est le sandwich de Huber, résultat classique. L'accepter demande un étalon, et c'est une fonctionnalité à part, à ouvrir si quelqu'un la demande.

5. **La note dit que l'AME d'un modèle mixte est conditionnel aux effets aléatoires estimés.** « AME of a mixed model: conditional on the estimated random effects, held fixed in the standard errors. » Pour un ajustement bayésien : « conditional on the estimated group-level effects », sans la seconde moitié, puisque les tirages portent leur incertitude.

   Trois quantités portent le nom d'effet marginal dans un modèle mixte à lien non linéaire : (1) conditionnelle aux effets aléatoires prédits de chaque groupe, (2) effets aléatoires à zéro, le « groupe typique », (3) marginale, intégrée sur la loi des effets aléatoires. Le calcul de spicy est (1), le défaut de `predict()` dans lme4, glmmTMB et nlme, que marginaleffects hérite. Stata `margins` après `melogit` donne (3) et refuse (1). ggeffects et emmeans donnent (2). Le lecteur d'un tableau ne pouvait pas savoir laquelle il lisait : l'information n'était que dans l'aide et l'article.

   - Options écartées pour ce lot : passer à (3) (code nouveau par classe, variance à étendre aux composantes de variance, oracles à refaire), passer à (2) (qu'aucune source lue ne recommande comme résumé de population), ajouter un argument de choix (engagement d'API). Elles restent à proposer à Amal. La note est le plus petit correctif : deux clés par langue et une condition, aucun nombre ne change.
   - La phrase n'apparaît pas pour un lien identité avec ordonnées aléatoires seules : l'AME n'y dépend pas des effets aléatoires. Avec une pente aléatoire, elle apparaît.
   - Un lien que `family()` ne sait pas lire garde la phrase, sauf `lme`, linéaire par classe.
   - L'avertissement de marginaleffects sur l'incertitude des seuls effets fixes reste avalé : la seconde moitié de la phrase le dit.
   - Sources, relevées à la page dans `dev/_source/2026-12-04/mixed_ame/evidence.md` :
     - Zeger, Liang et Albert 1988, p. 1049-1051
     - Fitzmaurice, Laird et Ware 2011, p. 474-485
     - Raudenbush et Bryk 2002, p. 301-304
     - manuel Stata [ME] melogit postestimation, p. 3-4
     - aides de lme4, de glmmTMB et de nlme
     - Arel-Bundock, Greifer et Heiss 2026, note 3 p. 178

6. **La console ne coupe plus un groupe de colonnes entre deux panneaux.** Un tableau de régression trop large se coupe entre deux modèles. Dès que `spicy_print_table()` reçoit des `spanners`, le découpage garde ensemble les colonnes d'un groupe, quelle que soit la valeur de `whole_spanners`, qui ne décide plus que de l'élargissement des colonnes au libellé du groupe. Pas de valeur nouvelle sur la fonction exportée.

7. **`lrt_change` est accepté pour une hiérarchie de `glm` gaussiens.** Le refus visait les familles à dispersion estimée, dont la vraisemblance de `logLik()` dépend de l'estimation de la dispersion. Pour la famille gaussienne c'est la vraisemblance normale exacte : le χ² est celui du jumeau `lm()` et de `lmtest::lrtest()` (11,3770901662 sur l'exemple du test, identique pour les trois, et 13,895285399 sous lien log). Gamma, inverse gaussienne, Tweedie et quasi gardent le refus.

   - Un `feglm()` gaussien garde le refus : l'exception exige un objet dont la première classe est `glm`, et aucun étalon n'a été cherché pour fixest.
   - Sous une variance robuste, la ligne Δχ² d'une hiérarchie gaussienne reste remplie, comme pour un `lm()`.
   - Le défaut ne change pas : la hiérarchie affiche le F de changement et `lrt_change` reste sur demande.

## Vérifié à la réunion des lots

- Un `fixest::fenegbin()` montre par défaut le θ que fixest estime (`fit$theta`). La note d'un `fixest::fepois(offset = ~log(t))` dit « Offset: log(t). », et celle d'un appel pondéré par `weights = ~w` dit « Weights: w. ». Aucun test ne couvrait ces cas : deux tests ajoutés.
- Un `glm.nb` pondéré avec offset et une note `I()` en Typst : la ligne θ vaut le theta de MASS, la note dit « Weights: w. Offset: log(t). », le segment brut passe et le reste est échappé.
- Sous `punct_space = "narrow"`, les phrases françaises de ce lot (« Pondération : », « Décalage (offset) : », « AME d'un modèle mixte : ») prennent l'espace fine devant le deux-points.

## Ce qui n'est pas fait

- HC0 et HC1 d'un `rlm` (point 4).
- L'AME marginal intégré d'un modèle mixte et le choix de l'estimand (point 5).
- Des poids dans les criblages univariables et par issue.
- L'offset d'une partie zéro dans la note.
