# ADR 2026-12-08 — Les défauts connus de la section C, avant l'envoi de la 0.15.0

**Statut** : décidé sous délégation le 2026-12-08, sur la demande d'Amal
(« on va corriger les défauts que tu as relevés, go continue commit
push »). Relu et validé par Amal le 2026-12-09 (« parfait ») : les choix
techniques, la phrase française de `test_lm_t_satterthwaite_cr`, et les
IC de Wald d'un écart type proche de 0 gardés tels quels.

## Contexte

`dev/points_ouverts_findings.md` (local) listait dix-sept défauts connus
au 2026-12-06. Quatre agents les ont reproduits par exécution sur
310d1135, sans toucher au dépôt. Leurs scripts sont dans le scratchpad
de la session (`inv_glmmtmb/`, `inv_render/`, `inv_classes/`,
`inv_tests/`).

## Décisions

Corrigés :

- **flextable dans une page HTML ou une diapositive revealjs** (point 4).
  `knit_print.spicy_flextable()` passait le HTML par `as.character()`,
  qui perd la dépendance `tabwid` de flextable. Sans sa feuille de style,
  la page fixait la taille des cellules : 40 px dans une diapositive, le
  tableau en débordait. La dépendance est rendue à knitr et à
  `print()` en session interactive. Le défaut existait dans la 0.14.1 :
  une ligne de NEWS.
- **Libellé d'une spline ou d'un polynôme de rms** (point 5). Un libellé
  donné à la variable (`x`) ou au terme (`rcs(x, 4)`) atteint chaque
  colonne, la marque de rms gardée (« Dose », « Dose' », « Dose'' »). Un
  libellé donné à une ligne l'emporte. Avant, seule la première colonne
  le prenait et la clé du terme ne faisait rien. Ligne de NEWS.
- **Tests Stan sans attente** (point 6). Aucun refus des classes Stan ne
  propose de jeton : la boucle de `.refusal_check_remedies()` ne
  rencontrait aucune attente. Elle saute désormais en le disant.
- **`df = "clusters"` sur une variance robuste propre** (point 11). Le
  message disait `vcov = "classical"` d'un coxph que la note dit
  robuste par grappes. Il dit maintenant que spicy ne peut pas compter
  les grappes de la variance robuste que le modèle calcule lui-même
  (survival `naive.var`, rms `clusterInfo`). La limite elle-même reste :
  `vcov = "CR0"` avec `cluster` donne les mêmes erreurs types.
- **Phrases d'inférence** (point 12). Dans `table_stack()`, la phrase
  d'inférence repasse avant celle des effets aléatoires, comme dans
  chaque panneau (`merge_kind(positional = TRUE)`). La note de
  `table_continuous_lm()` dit « t-test with cluster-robust Satterthwaite
  df », pour ne pas se lire comme le test de Welch, que SAS appelle
  « Satterthwaite ». Le message de lme4 parle de loi normale, comme la
  note.
- **LaTeX et babel français** (point 13). L'espace fine insécable
  s'écrivait `\,`, que babel French additionne à sa propre espace avant
  « : » et « ; ». Elle s'écrit `\nobreak\hskip.16667em\relax`, de même
  largeur sans babel, remplacée par babel avec lui. Mesuré en compilant.
- **AME des glmmTMB binomiaux négatifs** (point 9). marginaleffects lit
  les effets aléatoires au dernier point évalué par TMB, que sdreport()
  laisse hors de l'optimum. L'AME s'écartait de l'étalon de 4e-6 à 1e-5
  et dépendait de l'historique de l'objet. `.spicy_avg_ame()` tient les
  effets aléatoires à l'optimum le temps de l'appel. L'étalon tient à
  1e-6.
- **R² de Nakagawa d'un glmmTMB COM-binomial** (point 10). insight
  prend la branche binomiale quelle que soit la dispersion. Le R² est
  retiré, comme pour le bêta-binomial.
- En passant : `inline()` sur un `freq()` ou un `cross_tab()` refuse
  avec ses propres mots au lieu de nommer `as_structured()`. Les
  messages qui citent un modèle d'une liste en partie nommée lui donnent
  son nom, comme les en-têtes.

Non corrigés, avec la raison :

- **Lenteur d'un glmmTMB Tweedie dégénéré** (point 1). 97 % du temps est
  dans le modèle nul que performance réajuste, au gradient de glmmTMB
  quand la variance s'effondre. Les petits correctifs côté spicy ne
  ramènent pas le tableau près du temps d'ajustement. Sur des données
  saines, le R² prend une seconde.
- **IC immense d'un écart type proche de 0** (point 2). C'est
  l'intervalle de Wald exact sur log σ, le même pour lmer, glmmTMB et
  nlme. Aucun moteur ne déclare ces fits singuliers. Une phrase d'aide
  le dit (`?table_regression_mixed`, `re_ci`). Masquer ces cellules est
  une option laissée à Amal.
- Points 15 et 17 : déjà corrigés sur main. Point 14 : corrigé le
  13.11 et conforme à la spécification. Point 3 : fonctionnalité
  nouvelle, proposée pour la 0.16. Points 7, 8 et 16 : défauts amont.
