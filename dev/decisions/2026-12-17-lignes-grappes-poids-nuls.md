# ADR 2026-12-17 — La variance robuste sur les lignes du modèle : poids nuls, clm pondéré, rms

**Statut** : décidé sous délégation le 17 décembre 2026 (lot « grappes et
poids nuls » des lots « lignes du modèle »), à relire par Amal.

## Contexte

Les sondes du 17.12 ont comparé le tableau d'un ajustement « sale » à
celui du même modèle ajusté sur les lignes propres. Trois défauts
touchaient la variance robuste :

1. Une ligne de poids nul reste dans le cadre du modèle sans être une
   observation. Sous une variance robuste, le tableau la refusait à tort
   (« `cluster` has length 189 but the model requires length 184 ») ou
   affichait un nombre faux sans message : multinom CR1 (0,7233 au lieu
   de 0,6751) et ivreg HC0 (994,26 au lieu de 1021,28).
2. Un `clm` pondéré sous CR1 était refusé : la longueur attendue était la
   somme des poids (496) et non le nombre de lignes (400).
3. Un ajustement rms (ols, lrm, cph) qui avait perdu des lignes était
   refusé par `rms::robcov()`, qui attend une grappe par ligne d'avant la
   suppression des valeurs manquantes. Un Glm et un cph refusaient
   `cluster = ~grp` dès qu'une ligne manquait.

## Décisions

### 1. Poids nuls : calculé là où c'est exact, refusé ailleurs (W1, W2)

La référence est le même modèle réajusté sans les lignes de poids nul,
qui a les mêmes estimations. Un type robuste est calculé seulement si le
tableau entier (erreurs types, ddl, IC, p) est égal à celui de la
référence à 1e-8, et chaque égalité est un test. Ailleurs, refus avant
tout contrôle de longueur, avec la raison et le remède (retirer les
lignes de poids nul et réajuster).

Mesure classe par classe sur MASS::birthwt (5 poids nuls sur 189, 40
grappes), en écart relatif des erreurs types, avec sandwich 3.1.3,
clubSandwich 0.7.1 et rms 8.3.0 :

| Classe | Types | Décision | Écart mesuré du moteur seul |
|---|---|---|---|
| lm | CR0-CR3, CR1S | calculé (clubSandwich) | 0, grappe de 189 ou 184 valeurs |
| lm, glm, negbin | HC* | refusé (déjà, message étendu) | 184/189 pour HC0-HC1 |
| glm, negbin | CR* | refusé | clubSandwich échoue (« leading minor ») |
| ivreg (AER) | CR0-CR3, CR1S | calculé (clubSandwich) | 0 |
| ivreg (AER) | HC0, HC1 | refusé | 2,6 % |
| polr | CR1 | calculé (D M D, inchangé) | 0 |
| multinom, betareg, zeroinfl, hurdle | CR1 | calculé (D M D sur les lignes de poids positif) | vcovCL : 7 % (multinom), 2,6 % ; D M D : 1e-14 |
| clm | CR1 | refusé | scores recyclés contre les poids (5 %) |
| mlogit | CR1 | refusé | 0,1 % |
| gam, bam | CR1 | refusé | estimations différentes de la référence |
| glmmTMB | CR0, CR1 | calculé (inchangé) | 1e-12 |
| rms Glm | CR0 | calculé (robcov) | 0 |
| rms ols, lrm | CR0 | refusé | 4,5 %, 2,1 % |
| survreg, tobit, coxph, cph | — | sans objet | l'ajustement refuse un poids nul |
| lmerMod | CR* | inchangé | clubSandwich refuse tout poids a priori, raison vraie |

Note du 17.12 au soir : un autre lot refuse tout ajustement rms à poids
nuls à l'entrée de son cadre. Les lignes rms de ce tableau (Glm calculé,
ols et lrm refusés) sont donc doublées par ce refus. Elles restent
écrites et testées ici.

- **gam** : l'enveloppe de `R/vcov_mgcv.R` compte bien les mêmes lignes
  des deux côtés (le n du pain et celui de la viande se simplifient, la
  dispersion aussi). Mais le modèle n'est pas le même : mgcv construit
  la base des lissages et choisit leurs paramètres de lissage sur toutes
  les lignes, poids nuls compris. Mesuré : coefficients écartés de 2,5
  (GCV comme REML), 9,8 avec `fx = TRUE` (les nœuds suivent les
  valeurs). Il n'y a donc pas de référence ; refus, avec un message
  propre (pas « les estimations sont les mêmes »). `R/vcov_mgcv.R`
  n'est pas modifié.
- **Une fonction D M D** : `.polr_weighted_cluster_vcov()` devient
  `.weighted_cluster_vcov()`, qui sert le polr dont les poids ne font
  pas la somme des lignes (comme avant) et les cinq classes sous poids
  nuls. Hors poids nuls, ces classes gardent `sandwich::vcovCL()`.
- **Les grappes se comptent sur les lignes de poids positif** (W7).
  `.cluster_on_weighted_rows()` donne à une ligne de poids nul dont la
  valeur n'est portée par aucune ligne de poids positif (ou est
  manquante) la valeur de la première ligne de poids positif. Les
  autres gardent la leur, pour qu'un groupe d'effet aléatoire reste dans
  sa grappe (glmmTMB refuse une grappe qui coupe un groupe). Ces lignes
  n'apportent aucun score, et tout compte de grappes (G/(G-1), les ddl
  G - 1 de CR1S et de `df = "clusters"`, que `R/regression_df.R` lit
  dans le vecteur, les grappes que tire un rééchantillonneur) voit ainsi
  les grappes des observations. Un identifiant manquant sur une ligne de
  poids nul n'est plus refusé. La forme D M D compte G sur les lignes de
  poids positif ; glmmTMB, dont la grappe par défaut est son facteur de
  regroupement (non passé par `resolve_cluster()`), compte G de même
  dans `R/vcov_glmmTMB.R`. Mesuré par la sonde Z (variante V2, grappe
  40 entièrement à poids nul) : glmmTMB 392,46 contre 392,59, polr
  1,14166 contre 1,14203, rapport √((40/39)/(39/38)). Un vecteur d'une valeur par
  ligne de poids positif (la longueur de `nobs()`) est accepté et
  développé : un lm l'acceptait déjà, le changement de longueur attendue
  l'aurait cassé.
- **Lecture des poids** : `.fit_prior_weights()`, pour les seules classes
  du registre qui admettent un type HC ou CR. `$prior.weights` d'un glm
  (ses `$weights` sont les poids de travail), `$weights` de lm, ivreg,
  multinom, betareg, pscl, ols et lrm (lrm hérite de « glm » sans
  `prior.weights`), la colonne `(weights)` du cadre de polr, clm, mlogit
  et glmmTMB. mlogit : un poids par situation de choix.
- **Classe du refus** : `spicy_unsupported_vcov`, comme les autres refus
  d'un estimateur (le refus HC des poids nuls, non publié, était
  `spicy_invalid_input`).
- **Pas de clé i18n** : le message est une condition R, et
  `R/i18n.R` (en-tête) exclut les conditions du registre des chaînes :
  elles restent en anglais.

Options pesées : refuser toute variance robuste sous poids nuls (une
ligne, mais refuse lm et cinq classes exactes) ; calculer partout en
sous-ajustant sans les lignes (un réajustement caché, contraire à la
règle « les lignes se lisent dans l'ajustement »). Retenu : le tableau
mesuré, environ 200 lignes dans `R/vcov.R` dont la moitié de
commentaires.

### 1 bis. Jackknife et bootstrap sur les lignes de poids positif (W8)

Le jackknife faisait un réplicat par ligne du cadre, lignes de poids nul
comprises : SE(lwt) 1,7464682 au lieu de 1,7462629 (sonde Z ; la
reproduction rejouée sur l'arbre donne les mêmes chiffres, et le
leave-one-out à la main sur les 181 lignes 1,7462629). Le bootstrap
tirait parmi toutes les lignes. `.resample_rows()` garde, pour les deux,
les lignes de poids positif et la grappe coupée de même. Étalon : à
graine égale, le tableau de l'ajustement à poids nuls est égal à celui
de l'ajustement sans ces lignes : différence 0 pour lm, glm et glm.nb,
par ligne comme par grappe. Les classes qui atteignent les
rééchantillonneurs sont lm, glm et leurs héritiers. Les autres sont
refusées avant.

En passant, corrigé dans la validation de `cluster` : un `cluster` donné
avec `vcov = "bootstrap"` ou `"jackknife"` levait l'avertissement
« the cluster vector is ignored », alors que la variance est bien
calculée par grappes (bootstrap par grappe, jackknife leave-one-cluster-
out, notes « cluster bootstrap » et « leave-one-cluster-out »). Deux
tests l'appelaient déjà « stale » et l'étouffaient. Présent dans la
0.14.1.

### 1 ter. Les fonctions d'écran (W9)

`table_regression_uv()` et `table_regression_outcomes()` passent un
vecteur de la longueur de `data`, réduit par `na.action`. Sous des poids
nuls, la longueur attendue est désormais celle des lignes de
l'ajustement : le refus de longueur disparaît (calcul ou refus par la
vraie raison). La sonde `z05b_screens_cl.R` rejouée : lm CR1 égal, glm
CR1 et lm HC3 refusés avec la raison. Le conseil « give the column
name instead » ne peut plus être atteint depuis un écran : l'écran
vérifie que le vecteur a une valeur par ligne de `data` et le réduit
lui-même par `na.action`, sans `subset`. Rendre le texte du refus
dépendant de l'appelant demanderait une ligne dans
`R/regression_screen.R` (hors lot), non écrite.

### 1 quater. Le vecteur que reçoit clubSandwich (rejeu indépendant, 17.12 au soir)

Le rejeu indépendant du lot
(`dev/_source/2026-12-17/sondes/mesures_relecture/clus/rapport.md`) a
trouvé un cas que le lot cassait. Un lm ou un ivreg à poids nuls qui a
aussi perdu des lignes pour valeurs manquantes était refusé sous tout
CR*, avec le message « Clustering variable cannot have missing values »,
alors que la grappe n'a aucune valeur manquante. La 0.14.1 et le code
poussé calculaient ce cas pour un vecteur d'une valeur par ligne de
poids positif et refusaient les autres formes pour leur longueur.

Cause, lue dans la source de clubSandwich 0.7.1 puis exécutée :
`vcov_CR()` prend le vecteur tel quel quand il a une valeur par ligne de
sa matrice, soit les lignes de poids positif. Toute autre longueur passe
par `handle_vectors()`, qui le lit comme un vecteur des données de
l'appel : il en retire les positions de `na.action()`, puis les lignes
de poids nul. `.cluster_on_weighted_rows()` rend un vecteur sur les
lignes de l'ajustement, d'où les lignes manquantes sont déjà parties.
clubSandwich en retirait donc d'autres.

En reproduisant le cas sur d'autres données, un second effet est apparu,
plus grave que le refus. Quand les lignes de poids nul ferment les
données et que les lignes manquantes les précèdent, le vecteur mal
réduit a la bonne longueur et aucune valeur manquante : le calcul
passait sur des grappes décalées, sans message. Mesuré sur
nlme::Orthodont (27 sujets, poids nuls sur les 4 dernières lignes, 2
valeurs manquantes avant), sous CR2 : erreurs types de 1,430, 0,116 et
0,691 au lieu de 0,979, 0,075 et 0,763, soit de −9 % à +55 %. Les ddl de
Satterthwaite étaient faux aussi. Avec 8 lignes nulles et une valeur
manquante, l'écart va de −5 % à +2 %. Ce défaut n'existait que dans
l'arbre du lot : le code poussé et la 0.14.1 refusent ces formes pour
leur longueur.

Décidé : `.cluster_on_positive_rows()` réduit le vecteur aux lignes de
poids positif aux deux appels où clubSandwich forme la matrice,
`compute_model_vcov()` et le contraste de l'AME d'un lm
(`extract_ame_satterthwaite()`, qui passe le type et non la matrice).
Le vecteur a alors la longueur que clubSandwich prend telle quelle. Les
autres appels (`coef_test()`, `Wald_test()`, `linear_contrast()` avec
une matrice déjà formée) lisent la grappe dans les attributs de la
matrice.

Option écartée : rendre partout un vecteur sur les lignes de poids
positif. La forme D M D, les rééchantillonneurs et glmmTMB l'indexent
par les lignes de l'ajustement.

Vérifié après correction sur Orthodont, AER::CigarettesSW, MASS::quine
et birthwt, dans les deux dispositions (poids nuls épars, poids nuls en
fin de données). Un lm et un ivreg sous CR0 à CR3 et CR1S, les quatre
formes de grappe, `df = "clusters"`, les lignes AME et l'écran univarié
sont égaux au modèle réajusté et à `clubSandwich::vcovCR()` calculé sur
lui. Le jackknife et le bootstrap par ligne et par grappe (lm, glm de
Poisson) ainsi que polr, multinom, betareg, zeroinfl, hurdle et glmmTMB
sous CR1 le sont aussi, à 2,5e-14 près. Ces autres voies n'étaient pas
touchées par le défaut.

### 2. clm pondéré : une grappe par ligne (W3)

`.expected_cluster_length()` compte les lignes d'un clm comme celles
d'un polr. `cluster_lookup_data()` lit la même longueur. Vérifié par
l'étalon des données développées (poids entiers 1 à 3, carData::WVS, 300
lignes) : `vcovCL()` du clm pondéré égale `vcovCL(type = "HC0",
cadjust = TRUE)` du clm non pondéré sur les lignes répétées (5,7e-14),
comme la forme D M D. clm garde donc `vcovCL()`.

### 3. rms : la grappe que `robcov()` attend (W4, W5, W6)

- La convention de l'utilisateur ne change pas (une valeur par ligne
  utilisée ou par ligne des données sans `subset`).
  `.rms_robust_vcov()` développe le vecteur pour ols, lrm et cph : une
  valeur de remplissage aux positions de `na.action$omit` (positions
  dans les données après `subset`). Glm garde une valeur par ligne
  gardée. Aide lue : `?robcov`, argument `cluster` (rms 8.3.0).
- `.fit_na_action()` lit `$omit` d'un `na.action` de classe « delete ».
- `cluster_lookup_data()` prend le nombre de lignes de
  `.expected_cluster_length()` (et non `.spicy_nobs()`, `NA` pour un
  Glm), et lit les lignes d'un cph dans `rownames(fit$x)` quand
  `model.frame()` échoue.

### 4. Le message de longueur

- Une colonne lue (`cluster = ~id`, `"id"`) dont la longueur diffère :
  après ces correctifs, cela n'arrive que si les données ont changé
  depuis l'ajustement. Message propre
  (`.check_read_cluster_length()`), sans le conseil « give the column
  name instead ». mlogit en est exclu (grappes par situation de choix).
- Un vecteur donné : message inchangé, sauf sous poids nuls, où il
  donne les deux longueurs admises.

## Étalons

- Tableau de l'ajustement à poids nuls = tableau de l'ajustement sans
  ces lignes, colonnes numériques à 1e-8 : lm (CR0-CR3, CR1S, nom,
  formule, vecteurs de 189 et 184, grappe des seules lignes nulles, id
  manquant sur ces lignes, `df = "clusters"`), ivreg, polr, multinom,
  betareg, zeroinfl, hurdle, glmmTMB, Glm.
- Valeurs calculées à part : `clubSandwich::vcovCR()` sur la référence
  (lm CR2), `sandwich::vcovCL()` sur la référence (multinom, première
  erreur type 0,675109), `rms::robcov()` sur la référence (Glm).
- Poids nuls et lignes manquantes à la fois, deux dispositions (épars,
  poids nuls en fin de données) : lm (CR0-CR3, CR1S, quatre formes de
  grappe, `df = "clusters"`), lignes AME d'un lm à interaction, ivreg,
  écran univarié, égaux au modèle réajusté. Valeurs fixées, calculées
  sans spicy sur les 183 lignes qui comptent : erreurs types CR2 du lm
  (268,503356 ; 11,705093 ; 1,682138) et CR1 (à la main, clubSandwich
  et sandwich d'accord), ddl de Satterthwaite, AME de `age` et de `lwt`
  sous CR2, erreurs types CR2 de l'ivreg. Contre-épreuve : sans la
  réduction du vecteur, ces tests échouent.
- clm : `vcovCL()` des données développées.
- rms : `rms::robcov()` sur les lignes utilisées, ols, lrm, cph et Glm,
  NA seuls puis `subset` et NA, trois formes de `cluster`.
- Balayage `cluster = "g"` contre le vecteur des lignes utilisées, 22
  ajustements avec `subset` et NA : égaux partout (sonde, pas de test).
