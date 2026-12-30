# ADR 2026-12-10 — Régression de Firth (logistf) et glm à biais réduit (brglm2)

**Statut** : décidé sous délégation le 2026-12-10, dans le périmètre fixé
par Amal le 09.12 (« on va faire le 1 à 24 pour 0.15 »). C'est le point 23
de `dev/_source/2026-12-09/plan_0.15.md`. Les décisions 9 à 12 viennent
de l'audit indépendant du lot.

## Contexte

Sous séparation ou avec peu d'événements, la régression logistique se
fait par vraisemblance pénalisée. Deux paquets la donnent et la 0.14.1
les traitait mal (exécuté par moi, sonde ci-dessous) :

- `logistf::logistf()` était refusé comme classe inconnue.
- `glm(method = brglm2::brglmFit)` passait pour un glm ordinaire : titre
  « Logistic regression », R² de McFadden et de Nagelkerke, AIC, test du
  rapport de vraisemblance sous `nested = TRUE`.
- `brglm2::bracl()` sortait en « Poisson regression », et
  `brglm2::brmultinom()` en erreur brute de R.

## Décisions

### logistf, `flic()`, `flac()`

1. **Les lignes sont celles de l'ajustement.** B, erreur type de sa
   matrice de covariance, p et intervalle tels que le paquet les donne :
   vraisemblance pénalisée profilée par défaut, Wald sous `pl = FALSE`,
   ligne par ligne sous `plconf`. Le tableau ne calcule aucune autre
   inférence. Un `ci_level` différent du `1 - alpha` de l'ajustement est
   refusé : `confint.logistf(level = )` ignore `level` et rend du 95 %.
2. **Titre et note nomment la méthode** : « Firth logistic regression »,
   « … with intercept correction (FLIC) », « … with added covariate
   (FLAC) ».
3. **Libellé de l'erreur type** : « classical (Fisher information of the
   augmented data) ». `fit$var` vaut `(X' diag((w + h) p (1 − p)) X)⁻¹`,
   l'information de l'ajustement sur les données augmentées de Puhr et
   al. (2017, section 2). Ce n'est pas l'inverse du hessien de la
   vraisemblance pénalisée (écart de 0,002 à 0,003 sur les erreurs
   types), et elle diffère de celle de brglmFit `AS_mean`, le même
   estimateur, jusqu'à 1,3 %.
4. **FLIC.** L'erreur type de la constante est celle de Puhr et al.
   (2017, section 2) : racine du premier terme de `(X'WX)⁻¹` aux
   prédictions corrigées, avec un test de Wald pour cette ligne. Le
   paquet stocke 0,2767 là où la formule donne 0,4857. Son AME est
   refusé : la covariance de la constante corrigée avec les pentes n'est
   pas donnée par l'ajustement (section 5 du même article). [Révisé le
   2026-12-29 : l'AME est donné, voir `2026-12-29-ame-flic.md`.]
5. **AME** de logistf et de flac par marginaleffects, inférence de Wald
   par la méthode delta, dite dans la note. Pour un logistf, la note
   ajoute que ses probabilités prédites sont biaisées vers 0,5, ce que
   FLIC et FLAC corrigent. Refusé sous offset : `predict()` de ces
   classes le laisse de côté.
6. **Statistiques d'ajustement** : `n` par défaut, R² de Tjur sur
   demande. Aucune statistique de vraisemblance : l'ajustement ne la
   maximise pas, et les deux paquets donnent deux critères différents
   sous le nom d'AIC.
7. **`partial_chi2`** : test du rapport de vraisemblance pénalisée de
   chaque terme, type II ou III. La colonne de statistique d'un
   ajustement testé par profil s'intitule « LR χ² », pour ne pas se
   confondre avec le « χ² » du test partiel. Refusé pour flic et flac,
   avec un message qui renvoie à `drop1()` du paquet.
8. **Refusés** pour ces classes, avec ce qu'il faut faire : `nested =
   TRUE`, un `vcov` robuste, `standardized = "refit"`.

### brglm2

9. **Un `brglmFit` garde le chemin du glm** pour ses coefficients (z pour
   toutes les familles, comme `summary.brglmFit()`), et le titre nomme la
   réduction selon `type`. Sous `"AS_mixed"`, le défaut du paquet, une
   famille sans dispersion estimée (binomiale, Poisson) prend « mean bias
   reduction » : les coefficients et la variance y sont exactement ceux
   de `"AS_mean"`, et « mixed » accolé à « regression » se lit comme un
   modèle mixte. `type = "ML"` est un glm en tout point.
10. **Aucune statistique de vraisemblance** pour un ajustement à biais
    réduit : ni AIC, ni BIC, ni déviance, ni R² de McFadden, de
    Nagelkerke ou de déviance. La vraisemblance n'est pas maximisée, et
    la déviance nulle est celle du modèle nul ajusté par le même `type`
    (`?brglmFit`). Le R² de Tjur reste sur demande. `partial_chi2` est le
    test de Wald du terme, et `nested = TRUE` est refusé.
11. **`standardized = "refit"`** réajuste avec l'estimateur du modèle. La
    0.14.1 réajustait par maximum de vraisemblance et affichait donc
    d'autres coefficients (constat de l'audit).
12. **Refusés** : `bracl()`, `brmultinom()` et un `brnb()` dont le type
    n'est pas `"ML"`, chacun avec sa raison.

### formula.tools

logistf charge formula.tools, qui remplace `as.character()` d'une
formule pour toute la session. `anova()` de survival échoue ensuite sur
deux `survreg`, donc `nested = TRUE` aussi. Le refus du tableau nomme
maintenant cette cause et son recours, quand la méthode de formula.tools
est bien celle en vigueur : la formule du modèle rend une chaîne au lieu
de trois. Aucun contournement dans le code
du package : il faudrait toucher au registre S3. Dans les tests, un
crochet posé sur le chargement de formula.tools rétablit la méthode de
base.

## Écarté

- Recalculer les intervalles d'un logistf à un autre niveau : le paquet
  ne le fait pas juste.
- Montrer l'AIC d'un ajustement à biais réduit, comme le fait
  `summary.brglmFit()`.
- `partial_chi2` de flic et de flac par `drop1()` du paquet : possible,
  noté comme piste.
- Charger logistf dans le helper des tests pour rétablir la méthode de
  base : 3,8 s et 43 espaces de noms dans chaque session de tests, celles
  du check comprises.

## Chiffres

Exécuté par moi (`dev/_source/2026-12-10/audit_firth/firth_before.out`
et `firth_after.out`, `brglm2::endometrial`) :

| | 0.14.1 | main |
|---|---|---|
| `logistf` | refusé | « Firth logistic regression » |
| `brglmFit` par défaut, titre | « Logistic regression » | « … (mixed bias reduction) », puis « mean » après la décision 9 |
| lignes d'ajustement | n, McFadden 0,46, Nagelkerke 0,62, AIC 64,6 | n |
| `partial_chi2` | colonne vide | Wald : 3,57, 0,77, 11,26 |
| `nested = TRUE` | Δχ² = 19,68, p < ,001 | refusé |
| `bracl()` | « Poisson regression », n = 96, AIC 2044,9 | refusé |
| `brmultinom()` | erreur brute (`get1index`) | refusé, classé |

`AS_mixed` contre `AS_mean` : écart 0 sur les coefficients et la
variance en binomial et en Poisson, 5e-6 sur les coefficients d'un Gamma.

Exécuté par l'auditeur (scratchpad `audit_firth/`, quatorze points) :
B, erreur type, bornes et p égaux au paquet (écart 0) pour `pl`,
`plconf`, `firth = FALSE` et flac. `partial_chi2` contre `drop1()` et
`logistftest()` à 2e-11. AME contre marginaleffects à 0, contre la
méthode delta à la main à 3e-8. brglmFit, six types et cinq familles,
contre `summary()` : écart 0.

Exécuté par l'agent du lot : le réajustement standardisé d'un brglmFit
égale celui fait à la main (écart 0) pour un logit, un logit pondéré, une
gaussienne et un Gamma. En 0.14.1 l'écart du coefficient d'un logit
atteignait 2,1e-2.

## Taille

| Partie | Estimation du plan | Mesuré |
|---|---|---|
| logistf et brglm2, premier commit | 380 à 600 lignes de `R/` | `R/` +1133/−14, tests +885/−6 |
| corrections de l'audit | | `R/` +239/−51, tests +502/−32 |

Le premier commit dépasse l'estimation de moitié au moins : trois
classes au lieu d'une côté logistf, le registre et ses prédicats, les
messages de refus et les deux catalogues de langue.

## Vérification

Par l'agent : une soixantaine de fichiers de tests sans échec avant
l'intégration.

Par moi : la sonde avant et après ci-dessus, et 23 fichiers sur l'arbre
fusionné (19 398 attentes, un processus R par fichier, `CI=true`), sans
erreur ni cliché modifié. Le seul échec était étranger au lot : un test
de l'AME sous `offset =` attendait un message que `7d65a296` avait
changé. Corrigé par `5ef8dfe4`.

Par l'auditeur : les quatorze points ci-dessus, trois défauts
d'affichage, cinq messages inexacts et six détails, tous repris dans les
corrections.

Non vérifié : `as_structured()` et `inline()` contre le paquet, le rendu
Word et PDF.

Signalements amont possibles, scripts dans
`dev/_source/2026-12-10/upstream_logistf/`, rien d'envoyé :
`confint.logistf(level = )` qui ignore `level`, la variance de la
constante que stocke `flic()`, `flac()` appelé dans une fonction,
`flic()` sur une réponse transformée, formula.tools.

Références lues en texte : Puhr et al. (2017), Kosmidis et Firth (2009,
2021), Kenne Pagui et al. (2017). Sans PDF dans la bibliothèque : Firth
(1993), Heinze et Schemper (2002).

Après les corrections, par l'agent : 39 fichiers de tests sans échec
(19 500 attentes environ). Un cliché était resté périmé sur le main
depuis le premier commit, celui du refus d'une classe inconnue, qui
liste les classes admises : aucun agent n'avait relancé ce fichier.
Corrigé par `07b06fee`.

Après les corrections, par moi : onze fichiers sur l'arbre fusionné
(11 050 attentes, un processus R par fichier, `CI=true`), sans échec ni
cliché modifié.

Commits sur le main : `b5a9535d`, `5ef8dfe4`, `07b06fee`. Corrections :
`84e3dfa1`, puis `5914d1a6` pour la cause formula.tools nommée sur son
symptôme.

Barrière du 2026-12-11 sur `b49b7071`, arbre inchangé du début à la fin :
suite de 351 fichiers sans échec ni erreur (61 298 attentes), check fidèle
à 0 erreur, 0 avertissement et 1 NOTE (`.w` lu comme une variable globale
dans `.logistf_design_fit()`, corrigé ensuite), fichiers Stan, balayages
et fichiers de rendu hors CI sans échec.
