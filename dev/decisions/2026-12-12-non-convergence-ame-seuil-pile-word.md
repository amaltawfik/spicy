# ADR 2026-12-12 — Non-convergence dite pour toutes les classes, AME d'un prédicteur à seuil, pile et Word

**Statut** : décidé sous délégation dans la nuit du 11 au 12 décembre
2026, à relire par Amal. Trois lots, un commit chacun, pour qu'un lot
puisse être retiré sans les autres.

## Contexte

L'inventaire des points ouverts du 12.12 a confirmé par exécution deux
défauts anciens de `table_regression()`. Un `polr()` arrêté à sa limite
d'itérations s'imprimait comme un modèle convergé. Un prédicteur entré
par un seuil recevait un AME sans valeur : pour
`glm(am ~ hp + I(hp <= 120))`, la ligne `hp` affichait 0.00 et
p = .065. Les deux existent dans la 0.14.1 publiée. Le même soir, un
contrôle visuel des sorties Word, Typst et console a relevé six défauts
des piles et des légendes.

## Décisions

### 1. La non-convergence est dite pour toute classe qui la garde

La note « Model convergence problem: … » et l'avertissement
`spicy_nonconvergence` ne valaient que pour glmmTMB. Ils valent
maintenant pour chaque classe dont l'objet ajusté garde un verdict :
glm et ses héritiers, polr, svyolr, multinom, clm, clmm, lme4, mgcv,
fixest, pscl, betareg, rlm, nls, logistf, mlogit, geeglm, flexsurvreg,
selection et coxph sur données (début, fin].

- Le verdict est lu dans l'objet. Rien n'est réajusté.
- Trois fragments nouveaux nomment le verdict : limite d'itérations
  atteinte, gradient non nul au point d'arrêt, algorithme non convergé.
  Un code d'optimiseur inconnu est cité tel quel.
- Un tableau de plusieurs modèles garde la note de chacun, précédée de
  son nom.
- Un objet d'une autre forme que celle lue (autre version du moteur) ne
  donne aucun verdict : la lecture ne fait jamais échouer un tableau.
- Sans trace dans l'objet, donc sans détection : survreg et tobit, coxph
  sur données censurées à droite et `rms::cph()`, lme et gls,
  `rms::lrm()`, les ajustements en forme close.

Taille : un fichier nouveau, `R/regression_convergence.R` (environ
320 lignes, dont 110 déplacées depuis le lecteur glmmTMB), et 238 lignes
nettes dans `R/`.

Laissé à Amal : les statistiques d'ajustement d'un modèle non convergé
restent imprimées, sauf pour glmmTMB qui les blanchit déjà. La note de
glmmTMB cite encore le message brut de nlminb.

### 2. Pas d'AME de pente pour un prédicteur à seuil

Sous `ame_type = "slope"`, les cellules AME d'un prédicteur dont la
prédiction saute à un seuil restent vides, avec une phrase dans la note
et un avertissement `spicy_undefined_stat`. `"unit"` et `"sd"` ne
changent pas : la comparaison y est définie.

- Détection en deux temps. La formule d'abord : une variable prise dans
  un appel autre que l'arithmétique, les transformations lisses et les
  splines. Puis un test numérique sur les prédictions, par bissection,
  qui cherche un saut entre deux valeurs observées voisines.
- Seuls les prédicteurs qui ont une ligne de pente sont testés. Une
  variable sous `factor()` ne coûte rien.
- Un test qui échoue laisse l'AME tel quel.
- Coût mesuré quand le test se déclenche : 1 à 2 s par prédicteur pour
  un lm ou un glm, 2,5 à 7 s pour un modèle mixte ou un polr. Rien sans
  déclencheur.

Limites connues : le test regarde cinq lignes des données et suit un
saut par intervalle. Les formules secondaires (partie zi de glmmTMB) ne
sont pas lues. Un prédicteur entré seulement par `cut()` garde sa
ligne, en tirets.

Taille : 290 lignes dans `R/`, dont le test numérique et ses
commentaires.

### 3. Pile et Word : six défauts

- Word : l'en-tête et la note restent avec le corps, et le titre d'un
  bloc avec sa première ligne. Une pile dont les panneaux ont leur
  propre en-tête ne répète plus celui du premier panneau à la page
  suivante.
- Console : une pile coupée en largeur garde « LL » et « UL » sous leur
  intervalle. Il reste une coupe aux largeurs 40 à 48, où le groupe
  dépasse la console.
- Un tableau sans titre n'a plus de légende vide dans tinytable.
- La légende Word suit la langue : « Tableau 1 : ».
- Un tableau d'outcomes coupé titre sa colonne « p », et non
  « p (Estimate) ».
- Sous un style qui met les effectifs dans l'en-tête, la note d'une
  pile dit N une seule fois.

Laissé à Amal : avec une flextable antérieure à 0.9.10, l'en-tête d'une
pile se répète comme avant, sans erreur. L'autre choix serait d'exiger
0.9.10 pour la sortie Word d'une pile.
