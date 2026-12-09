# ADR 2026-12-09 — Termes à plusieurs colonnes en bloc, lignes retirées dans la note

**Statut** : décidé sous délégation le 2026-12-09, sur la demande d'Amal
(« pour chaque point, indique ta reco pro, on va tous les traiter », puis
« pour le point 3, pk on ne fait pas La réponse durable est un bloc […]
Pour le reste, je te suis, mais met ds 0.15 5 et 6 »). Remplace le
point 5 de l'ADR du 2026-12-08 : le libellé d'une spline de rms recopié
sur chaque colonne (« Age », « Age' », « Age'' ») n'a jamais été publié.

## Contexte

Après le lot du 08.12, la section C de `dev/points_ouverts_findings.md`
gardait huit points, et la section D la phrase sur les lignes retirées
pour valeur manquante. Ce lot traite tout ce qui se corrige dans spicy.
Les points amont (Tweedie de glmmTMB, `last.par` de marginaleffects,
gt vers Word, légende Typst de flextable) restent des signalements à
écrire.

## Décisions

- **flextable vers PDF avec pdflatex** (C.3). pdflatex s'arrêtait sur
  l'espace de l'alignement décimal (U+2007) et sur l'espace fine
  insécable (U+202F), que le LaTeX de flextable écrivait tels quels.
  `knit_print.spicy_flextable()` les écrit comme les sorties gt et
  tinytable, le signe moins aussi. Le défaut existait dans la 0.14.1 :
  une ligne de NEWS.
- **R² de Nakagawa calculé seulement s'il est montré** (C.2). Un tableau
  sans ces lignes ne réajuste plus le modèle nul, ce qui prenait des
  minutes sur certains `glmmTMB()`. Le Tweedie dégénéré (C.1) garde son
  coût quand le R² est demandé : le défaut est dans le gradient de
  glmmTMB.
- **R² et ICC d'un modèle mixte binomial à essais** (C.4). Les deux se
  calculent sur les essais, de la même façon. Un modèle `cbind()` reçoit
  sa ligne d'ICC, et son R² ne dépend plus de la façon dont les lignes
  regroupent les essais : 0,09 et 0,19 pour `lme4::cbpp`, au lieu de
  0,35 et 0,78. C'est la règle des pseudo-R² des glm de la 0.15.0, où
  un `cbind()` vaut ses lignes 0/1 développées.
- **Termes à plusieurs colonnes en bloc** (C.5 et C.7). `poly()`,
  `splines::ns()`, `splines::bs()` et les `rcs()`, `pol()` et `lsp()` de
  rms s'affichent comme un facteur : un en-tête, puis une ligne par
  colonne. L'en-tête porte le test du terme et l'AME de la variable. Un
  libellé donné à la variable ou au terme nomme l'en-tête, les lignes
  gardent le nom de leur colonne (« 1 », « 2 », ou « x », « x' » pour
  rms). `inline()` atteint une colonne comme un niveau. En disposition
  `flat`, l'AME va sur une ligne au nom du terme, au-dessus des
  colonnes. Pourquoi un bloc plutôt que la marque de rms recopiée :
  « Age (years)'' » se lit mal pour qui ne connaît pas rms, alors que le
  bloc est la mise en page d'un facteur, que tout lecteur connaît, et le
  test du terme y trouve sa place.
  Une colonne de rms peut porter le nom d'un terme linéaire d'un autre
  modèle (`hp` d'un `lm` à côté de la première colonne d'un
  `rcs(hp, 4)`). Les deux restent deux lignes : `.reg_key_rows()`
  donne une clé à part aux lignes qui partagent un nom sans partager un
  rôle, et les sorties `tidy()` et `long` reprennent le nom du modèle.
- **Facteur entré par `i()` dans fixest** (C.6). Un `i(x)` simple (une
  référence au plus, sans interaction, sans `keep`, `drop` ni `bin`,
  hors `sunab()`, une seule fois dans la formule) s'affiche comme un
  facteur de lm : en-tête, ligne de référence, lignes nommées
  `factor(Month)6` pour une variable numérique, `m` suivi du niveau pour
  un facteur. Il remplit le bloc de `factor(Month)` d'un `lm()` placé à
  côté. Le libellé du terme (`"i(Month)"`) nomme l'en-tête. Les
  interactions gardent les noms de fixest.
  En passant : l'AME d'une variable numérique entrée par `i()` ne
  s'affiche pas, parce que marginaleffects la prend comme un nombre et
  rend une pente. L'avertissement disait que l'AME figurait sur les
  lignes des coefficients. Il dit maintenant pourquoi elle manque et
  comment l'obtenir (faire de la variable un facteur). Un AME par
  catégorie pour ce cas serait une fonctionnalité nouvelle.
- **Lignes retirées pour valeur manquante** (ancien C.3, passé en D).
  Une phrase dans l'emplacement `missing` de la note : « Rows with
  missing values removed: 12. », par modèle quand les nombres
  diffèrent. Le nombre vient de ce que le modèle a enregistré :
  `na.action()`, l'attribut de son model frame (betareg, pscl,
  flexsurv, glmmTMB), la liste `delete` de rms, `obsRemoved` de fixest
  quand aucun effet fixe n'a retiré d'observation. Jamais le nombre de
  lignes des données moins `nobs()`, que fausseraient les poids nuls,
  les événements d'un Cox et la taille pondérée d'un plan d'enquête.
  Rien n'est écrit quand le nombre est nul ou inconnu. Activé par
  défaut.

## Ce qui reste

- Tweedie de glmmTMB (C.1) : défaut amont. Le gradient ralentit quand la
  puissance estimée approche 2, sans rapport avec performance ni avec
  l'effet aléatoire. Brouillon de signalement écrit, à compléter par une
  passe du reprex sur une machine au repos.
- Points amont (C.8), instruits le 09.12. Deux brouillons sont prêts :
  glmmTMB (`get_pars()` lit `last.par`, la cible n'est pas
  marginaleffects) et gt (commentaire sur #1098 pour les filets du
  .docx). Deux points sont classés sans signalement, parce que le
  comportement est documenté en amont : le diviseur d'insight pour un
  binomial à essais, et le titre flextable que Quarto ignore. Reste à
  vérifier dans spicy si un tableau flextable garde son titre sous
  Quarto.

## Vérification

Barrière du 2026-12-09 sur `bd2ba850`, arbre inchangé du début à la fin.

- Suite complète : 8 117 blocs, 56 602 attentes, 0 échec, 0 erreur, 105
  blocs sautés. Les trois fichiers de rendu et les onze fichiers lancés
  hors CI pour Stan : 0 échec, 0 erreur.
- Check sans les packages suggérés (`_R_CHECK_DEPENDS_ONLY_`) : 0 erreur,
  0 avertissement, 0 note.
- Check fidèle à CRAN (`NOT_CRAN = "false"`, contrôles distants,
  manuel) : 0 erreur, 0 avertissement, 2 notes, sans lien avec ce lot.
  L'identifiant ROR est dit « possibly invalid » alors que le registre
  le rend actif, comme aux barrières précédentes. L'exemple de
  `code_book()` a pris 5,44 s pour un seuil de 5 s (voir l'ADR du
  codebook du même jour).
- pkgdown, orthographe, sentinelle ASCII et air : rien à signaler.
