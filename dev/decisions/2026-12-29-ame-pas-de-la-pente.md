# ADR 2026-12-29 : le pas de la pente d'un AME se règle, et aucune ligne ne sort de la moyenne

**Statut** : décidé sous délégation le 29.12, rapporté à Amal le même
jour.

## Contexte

L'AME d'un prédicteur numérique est la moyenne, sur les lignes du
modèle, de la pente dY/dX. marginaleffects 1.0.0 la calcule par une
différence centrée entre x - h/2 et x + h/2, avec h = 1e-4 fois
l'étendue de la variable. Le pas est absolu et commun à toutes les
lignes. Pour un prédicteur lu à travers une transformation, deux défauts
en découlent.

1. Une ligne dont la prédiction n'existe pas d'un côté du pas sort de la
   moyenne sans avertissement. Le NEWS de marginaleffects 1.0.0
   l'annonce : « Comparison rows are now dropped when either prediction
   is missing. » Le tableau affichait alors un AME calculé sur une partie
   de l'échantillon.
2. Le pas est trop grand pour une transformation qui se courbe près des
   petites valeurs (`log(x)` quand x couvre plusieurs ordres de grandeur,
   `1/x`), même quand aucune ligne ne sort.

La voie fermée du `lm` sous `vcov = "CR2"` ou `"CR3"` rendait autre
chose pour les mêmes modèles : `NaN`, avec l'avertissement brut « NaNs
produced » de R pour `sqrt` et `log`.

Le défaut est publié : mêmes chiffres sur la 0.14.1 et sur la branche de
développement, sans avertissement d'aucun côté.

## Mesures (exécutées, n = 300, valeur exacte par dérivée analytique)

| modèle | AME exact | affiché | lignes gardées |
|---|---|---|---|
| glm binomial, `I(x^1.5)`, 60 zéros | 0,10665987 | 0,13332484 | 240 |
| lm, `I(x^1.5)`, 60 zéros | 0,20722725 | 0,25903406 | 240 |
| glm binomial, `sqrt(x)`, 60 zéros | infini | 0,1138784 | 240 |
| glm binomial, `sqrt(k)`, compte entier avec zéros | infini | 0,059209445 | 240 |
| lm, `log(inc)`, revenus de 10 à 500 000 | 0,0049417084 | 0,0029463787 | 275 |
| lm, `log(inc30)`, de 30 à 500 000 | 0,0017222789 | 0,0018692468 | 300 |
| lm, `log(emp)`, entiers de 1 à 50 000 | 0,042997704 | 0,018238583 | 269 |
| lm, `sqrt(tiny)`, trois valeurs de 1e-6 à 1e-4 | 1,6429743 | 0,24117185 | 297 |
| lm, `I(1/pos)`, une valeur à 1e-5 | -637,79147 | 1,6123716 | 300 |
| glm.nb, `log(inc)` | 0,001651904 | 0,00083329472 | |
| lm, `log(inc1k)`, de 1 000 à 100 000 | 0,00010087898 | 0,00010087921 | 300 |
| témoins `log1p(x)`, `sqrt(x)` loin de 0 | justes | justes | toutes |

Un pas plus petit règle le second défaut. Pour `log(inc)`, la pente
moyenne vaut 0,0024630 au pas par défaut, 0,0052168 au dixième,
0,00518094 au centième, 0,0051805924 au millième et 0,0051805889 au
dix-millième, pour 0,0051805888 exact. Pour `sqrt(x)` en 0, les 60
lignes sortent à tous les pas : la pente y est infinie.

## Décision

- Sont contrôlés les prédicteurs numériques que le modèle lit à travers
  un appel où le pas peut poser problème : `log`, `sqrt`, une puissance
  non entière ou négative, une division par la variable, toute fonction
  inconnue. Un prédicteur nu ou pris dans des appels lisses sur toute la
  droite réelle ne paie rien, et son AME ne change pas.
- Sous `ame_type = "slope"`, un pas convient quand la prédiction existe
  des deux côtés pour chaque ligne et chaque catégorie de résultat, et
  quand les pentes au pas e et au pas e/10 s'accordent à 1e-6 près en
  moyenne. Le pas du moteur est essayé d'abord. S'il convient, le
  résultat reste tel quel. Sinon l'AME du prédicteur est recalculé au
  premier pas plus petit qui convient.
- Quand aucun pas ne convient, la ligne reste et ses cellules sont
  vides, avec un avertissement `spicy_undefined_stat` et une phrase de
  note. Deux raisons distinctes : la prédiction n'existe pas à côté de
  certaines valeurs observées, ou la pente ne se stabilise pas.
- Sous `"unit"` et `"sd"`, les deux points comparés doivent exister pour
  chaque ligne. Sinon la cellule est vide, pour la même raison.
- Une seule fonction décide du pas, pour toutes les voies : l'enveloppe
  autour de marginaleffects, la voie fermée du `lm` et l'AME d'un modèle
  ordinal à offset. Les deux voies d'un `lm` donnent le même nombre ou la
  même cellule vide.
- La règle n'a aucune borne absolue. Un AME change d'échelle avec
  l'unité du prédicteur, et la décision doit être la même pour une dose
  en molaire et pour la même dose en nanomolaire. Le recalcul passe donc
  par la comparaison de x - e/2 et x + e/2 divisée par e, que le moteur
  accepte sans plancher sur e.
- spicy ne s'appuie plus sur ce que le moteur fait d'une prédiction
  manquante. Un prédicteur dont le pas par défaut échoue ne lui est pas
  envoyé à ce pas.
- Au pas réduit, l'erreur type vient d'une jacobienne à pas réglés sur
  l'erreur type de chaque coefficient (1e-2 fois se, différence centrée
  extrapolée une fois). La différence avant du moteur y perd de 3e-4 à
  1,5e-3 sur un `polr`, parce qu'elle dérive une pente déjà numérique.
  Ce pas ne dépasse jamais 0,01 fois la taille du coefficient, ou 0,01
  quand le coefficient est plus petit que 1. Sans cette borne, un
  paramètre que les données ne disent pas (le logarithme d'une variance
  nulle, dont l'erreur type vaut 3428) donnait une erreur type d'AME de
  9,0 pour 0,0070.
- Aux autres pas, la jacobienne reste celle du moteur, une différence
  avant. Mesurée sur 19 cas et neuf classes contre une jacobienne exacte,
  son erreur relative sur l'erreur type a pour médiane 5,6e-6 et pour
  maximum 1,8e-4 (1,1e-3 pour un `glmmTMB` qui n'a pas convergé). Elle ne
  se voit dans aucun tableau. La version extrapolée descend à 1e-8 et
  demande jusqu'à quatre fois plus de temps.
- Une seule règle dit quand un AME n'est pas défini, pour toutes les
  classes. Elle cherche d'abord un saut de la prédiction, puis lit les
  prédicteurs pour lesquels aucun pas ne convient ou dont l'augmentation
  sort du domaine. La ligne reste, vide. Elle ne disparaît que si
  `cut()` et les appels du même genre sont seuls à tenir le prédicteur :
  ses effets sont alors ceux des classes. Quand un `cut()` est en cause,
  l'avertissement conseille de laisser sa dernière classe ouverte. Les
  voies propres à `nls` et à `mlogit` passent par cette règle. Elle
  remplace un second contrôle, né le même jour dans le lot des codages,
  qui parlait du même prédicteur une deuxième fois.

## Pesée

Quatre voies ont été comparées.

1. La garde seule : cellule vide dès qu'une ligne sort ou que le pas ne
   suffit pas. C'est le plus petit correctif. Elle laissait sans AME un
   cas courant où il existe, `log(revenu)` sur plusieurs ordres de
   grandeur.
2. La garde et un pas qui se stabilise. Retenue.
3. Un pas fixe plus petit pour tout le monde. Tous les nombres publiés
   bougeaient, le bord du domaine restait sans réponse et le bruit
   d'arrondi augmentait là où le pas par défaut est bon.
4. La dérivée analytique de la formule. Exacte, mais limitée aux
   fonctions que `D()` connaît et aux classes dont la prédiction se lit
   dans les termes.

Taille : 758 lignes nettes dans `R/` (surtout `regression_ame_step.R`) et
807 dans les tests. Un modèle sans transformation ne demande aucune
prédiction de plus. Pour un `lm` ou un `glm` de 300 lignes avec un
prédicteur transformé, le surcoût reste sous la seconde, dans le bruit de
la mesure (machine chargée, une seule mesure).

## Étalons (exécutés)

La valeur exacte est la moyenne des dérivées analytiques.

| modèle | 0.14.1 | maintenant | exact |
|---|---|---|---|
| lm, `log(inc)` | 0,00294638 | 0,00494171181 | 0,00494170837 |
| même modèle, CR2 | 0,00294638 | 0,00494171181 | 0,00494170837 |
| lm, `log(emp)` | 0,0182385829 | 0,0429977377 | 0,0429977038 |
| lm, `sqrt(tiny)` | 0,241171845 | 1,64297482 | 1,6429743 |
| lm, `I(1/pos)` | 1,61237 | -637,791491 | -637,791466 |
| glm.nb, `log(inc)` | 0,000833294724 | 0,00165190493 | 0,00165190403 |
| polr, `log(inc)`, 1re catégorie | 5,6367e-5 | 1,13739486e-4 | 1,13739413e-4 |
| lm, `log(conc)`, de 1e-9 à 1e-5 | non mesuré | 5,63008441e7 | 5,63008427e7 |

L'erreur type d'un `lm` égale la valeur exacte à 1e-5 près, celle d'un
`polr` à offset le calcul à la main à 1e-4 près. Multiplier la variable
par 1e-9 multiplie l'AME par 1e9 et ne change aucune décision. Quand le
pas par défaut convient, l'AME et l'erreur type restent celles du moteur
à 1e-12 près. Le balayage de toutes les classes du registre a vidé
`sqrt(x)` avec 40 zéros dans 85 ajustements sur 85 et donné la pente de
`log(x)` sur huit ordres de grandeur dans les classes qui avaient une
valeur de référence. brms n'a pas été vérifié sur ce point.

## Ce que font les autres (lu, sources dans le dossier de recherche)

- Stata ne publie pas sa règle de pas pour `margins` ([R] margins,
  Methods and formulas, p. 57). Mata `deriv()` cherche un pas adaptatif
  par point ([M-5] deriv(), p. 6).
- Le package R `margins` 0.3.28 prend un pas commun à toutes les lignes,
  max(|x|, 1) fois la racine de 1e-7, puis `mean(na.rm = TRUE)`.
- marginaleffects 1.0.0 prend 1e-4 fois l'étendue et retire les lignes
  sans prédiction. Son auteur écrit dans l'issue 840 qu'il ne connaît
  pas de défaut fondé qui marche partout.

## Limites

- Un bord de domaine où la dérivée ne se prend que d'un côté reste sans
  AME (`I(x^1.5)` en 0, dont la pente à droite vaut 0). L'aide le dit.
  Compter la pente d'un seul côté est un choix de définition, à proposer.
- Une variable dont les valeurs couvrent plus d'ordres de grandeur que
  la précision machine n'en laisse à un pas commun reste sans AME, avec
  la raison « la pente ne se stabilise pas ». De même pour `log(x)` au
  coefficient presque nul devant le niveau de la prédiction (1e-9 pour
  5) : l'arrondi passe avant la convergence.
- L'erreur type des autres prédicteurs du même modèle bouge de 6e-6 à
  2e-4 en relatif. Une prédiction manquante obligeait le moteur à une
  jacobienne numérique pour tout l'appel. Elle est de nouveau analytique,
  et exacte pour un `lm`.

## Amont

Le retrait des lignes est voulu par marginaleffects. Ce qui manque est
un signal. Dossier préparé, rien n'est posté.
