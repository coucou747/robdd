# État de l'art — Vérification et preuve de règles de finales aux échecs

**Date de revue : 14 novembre 2026**  
**Périmètre :** finales à trois et quatre pièces (rois inclus), règles géométriques et stratégiques, bases WDL/DTM, ROBDD, vérification exhaustive, SAT/SMT et preuve assistée.  
**Objectif :** situer un projet qui compile des règles échiquéennes en prédicats ou relations booléennes, les compare à des tables de finales exactes et génère des contre-exemples ou des certificats.

## 1. Résumé exécutif

La vérification informatique de règles de finales **n'est pas nouvelle**. Dès les années 1980, des travaux construisaient des stratégies `KPvK` correctes, produisaient automatiquement des règles de classification et les validaient sur l'ensemble du domaine concerné. En 1989, des assertions de Troïtski ont été confrontées à une base exhaustive. En 1992, une méthode vérifiait la cohérence de programmes de finales, sur toutes les positions légales couvertes, sans base préexistante. Depuis 2005, des travaux associent calcul symbolique et logique formelle ; depuis 2013–2019, la correction d'une stratégie `KRvK` a été étudiée par SAT, puis démontrée dans Isabelle/HOL, y compris pour des échiquiers de dimensions variables.

**Ce qui reste intéressant** n'est donc pas d'affirmer pour la première fois qu'une règle `KPvK` peut être vérifiée, mais de réunir dans un cadre reproductible : (i) un langage précis de règles géométriques, (ii) une vérification symbolique universelle par ROBDD, (iii) la production et la minimisation de contre-exemples, (iv) la recherche des hypothèses manquantes, et (v) des certificats vérifiables séparément du générateur des tables.

La revue distingue soigneusement une **preuve exhaustive relativement à un modèle fini** d'une **preuve formelle certifiée** par un assistant de preuve. Ce sont deux niveaux d'assurance différents.

## 2. Typologie des méthodes et niveau de garantie

| Méthode | Ce qui est produit | Garantie et limite |
|---|---|---|
| **Analyse rétrograde exhaustive** | Valeur WDL/DTM de chaque position légale d'une finale | Exhaustivité *si* les règles, les transitions et l'algorithme sont corrects ; ne prouve pas seule une règle exprimée en langage naturel. |
| **Vérification d'une règle contre une table** | Test de toutes les positions couvertes, éventuellement avec témoins d'échec | Preuve universelle **relative à la table et au modèle** ; erreurs communes possibles. |
| **Vérification symbolique BDD/ROBDD** | Inclusion, égalité ou vacuité d'un ensemble de contre-exemples | Même portée logique que l'exhaustif, sans énumération explicite ; dépend de la correction de l'encodage et du moteur BDD. |
| **SAT/SMT** | Validité d'obligations propositionnelles/arithmétiques, ou contre-modèles | Convient aux invariants locaux et aux contraintes géométriques ; une propriété locale ne suffit pas toujours à démontrer la terminaison d'une stratégie. |
| **Assistant de preuve (HOL4, Isabelle/HOL)** | Théorème dérivé d'un modèle formel du jeu | Garantie plus forte selon le noyau logique et les composants de calcul auxquels la preuve fait confiance. |
| **Apprentissage de règles** | Arbre de décision, concepts explicatifs ou méthode de jeu | Une règle apprise n'est pas exacte par construction ; une validation indépendante reste nécessaire. |

**Définitions essentielles.** `KPK` (ou `KPvK`) signifie roi et pion contre roi ; `KRK`/`KRvK`, roi et tour contre roi ; `KBNK`/`KBNvK`, roi, fou et cavalier contre roi. Le symbole « pièce » inclut les deux rois.

## 3. Jalons scientifiques majeurs

### 3.1. 1980–1984 : stratégies correctes et induction de règles `KPK`

**Max Bramer — stratégies correctes par raffinement itératif (1980, 1982).** L'article de 1982, *Machine-Aided Refinement of Correct Strategies for the Endgame in Chess*, propose de tester la correction d'un algorithme de jeu puis de l'affiner jusqu'à obtenir une stratégie correcte. Les domaines traités sont `KPK`, `KRK` et `KQK`. Il distingue une stratégie **correcte** (qui garantit le bon résultat) d'une stratégie **optimale** (qui recherche, notamment, un gain aussi rapide que possible). **Portée :** stratégies validées, et non certification formelle moderne du code dans un assistant de preuve. [1]

**Alen D. Shapiro et Timothy B. Niblett — induction structurée (1982).** *Automatic Induction of Classification Rules for a Chess Endgame* annonce des règles de décision induites automatiquement qui **classifient correctement toutes les positions légales `KPK` avec les Noirs au trait**. Il ne faut pas étendre sans vérification cette garantie à toutes les positions `KPK`, quel que soit le trait. [2]

**Timothy B. Niblett — validation de stratégies (thèse, 1982).** La thèse *Validation of Machine-Oriented Strategies in Chess Endgames* étudie la synthèse et la validation de stratégies sur la base d'un modèle de théorie des jeux. Elle distingue la correction de la stratégie de celle du programme qui l'implémente ; cette dernière n'est pas formellement établie par la méthode décrite. Niblett a également publié une stratégie `KPK` présentée comme démontrablement correcte. [3]

**Shapiro — induction structurée et interprétabilité (thèse, 1984).** La génération de règles compréhensibles par les joueurs, notamment via *Interactive ID3*, est étudiée sur `KPK` et sur un sous-domaine plus complexe de `KPKR`. Ce travail anticipe directement la recherche d'« hypothèses explicatives » plutôt que la seule classification brute. [4]

### 3.2. 1989–1993 : validation de théories et règles garanties

**Herschberg, van den Herik et Schoo (1989).** *Verifying and Codifying Strategies in the KNNKP(h) Endgame* vérifie par une base rétrograde **deux propositions formulées par Troïtski en 1934**, relatives à deux cavaliers contre un pion `h`. Les deux assertions sont confirmées dans le domaine examiné. C'est un exemple clair de vérification informatique d'énoncés échiquéens antérieurs. **Limite :** finale à **cinq pièces**, hors du périmètre actuel d'un moteur limité à quatre. [5]

**Wilhelm et Stephan Barth (1992).** *Validating a Range of Endgame Programs* combine connaissances échiquéennes, recherche et éventuellement tables locales. Les évaluations peuvent être des **intervalles garantis**, portant aussi sur la distance jusqu'au mat ou à un coup irréversible. La validation vérifie la cohérence des évaluations sur **toutes les positions légales couvertes par les règles**, sans nécessiter de table exhaustive préexistante. Applications annoncées : `KPK`, `KQKP`, `KQKQ`. **C'est l'antécédent méthodologique le plus direct pour un vérificateur automatique de règles exactes.** [6]

**John Nunn (1993).** *Extracting Information from Endgame Databases* systématise les usages des tables : corriger la théorie existante, explorer les zugzwangs réciproques, découvrir des règles générales et identifier les positions instructives. **Limite :** l'extraction de connaissances n'est pas nécessairement une certification de règles universelles. [7]

### 3.3. 1997–2010 : extraction automatisée de connaissances

**Michael Schlosser (1997).** *Knowledge Discovery in Endgame Databases* utilise des **arbres de décision** et s'intéresse à la découverte automatique de caractéristiques pertinentes. Ce courant cherche à convertir des tables exactes en modèles plus courts et intelligibles. Une classification apprise doit ensuite être contrôlée sur l'ensemble des positions si l'on veut en faire un théorème. [8]

**Guid, Možina, Sadikov et Bratko (communication 2009, publication 2010).** *Deriving Concepts and Strategies from Chess Tablebases* combine recherche minimax spécialisée et apprentissage par arguments (*argument-based machine learning*, ABML), afin de construire des indications pédagogiques sur `KBNK`. Il s'agit de **synthèse semi-automatique de concepts et de stratégies**, pas d'une preuve indépendante que chaque instruction est optimale sur toutes les positions. [9]

### 3.4. 2005 : tables de finales formellement reliées aux règles du jeu

**Joe Hurd (2005).** *Formal Verification of Chess Endgame Databases* formalise le jeu dans **HOL4** et calcule des ensembles de positions à l'aide de **BDD BuDDY**. Le travail couvre **toutes les finales sans pions jusqu'à quatre pièces** et produit des résultats reliant les ensembles symboliques au modèle logique des règles du jeu.

C'est la référence la plus proche d'une architecture associant **ROBDD et preuve formelle de finales**. Il faut toutefois distinguer la correction des tables, qui est l'objectif central de Hurd, et la certification de règles pédagogiques du type « opposition », « carré du pion » ou « cases clés », qui ne constitue pas son principal résultat. La chaîne de confiance décrite repose sur HOL4 et l'intégration du moteur BDD ; elle ne doit pas être assimilée sans nuance à une vérification formelle de chaque instruction machine du moteur BDD. [10]

### 3.5. 2013–2019 : preuve d'une méthode de jeu `KRK`

**Maliković et Janičić (2013).** Des obligations de correction d'une stratégie `KRK` sont réduites à SAT grâce au système URSA. Les auteurs démontrent automatiquement des propriétés importantes de la stratégie, mais indiquent les limites de cette approche pour assembler une preuve de correction totale, notamment lorsque l'induction ou la terminaison est nécessaire. [11]

**Marić, Janičić et Maliković (2015).** Une spécification exécutable et une **preuve de correction totale** de la stratégie `KRK` sont construites dans **Isabelle/HOL**, en utilisant notamment **Z3** pour les lemmes arithmétiques. [12]

**Janičić, Marić et Maliković (2019).** Les méthodes sont développées jusqu'à établir une propriété plus générale : **il existe une stratégie gagnante `KRK` sur un échiquier `n × n`, pour tout `n > 3`**, dans le modèle formalisé de l'article. Contrairement à une table 8×8, cet énoncé concerne une famille infinie de tailles d'échiquier. [13]

### 3.6. 2026 : prépublication sur la vérification des étiquettes WDL

**Alexander Pavlov (avril 2026, prépublication arXiv).** *Capture-Quiet Decomposition: A Verification Theorem for Chess Endgame Tablebases* propose de séparer les positions **terminales**, celles disposant d'une **capture/promotion**, et celles dont les coups conservent le matériel. Le texte revendique une comparaison expérimentale avec une vérification rétrograde sur **517 finales jusqu'à six pièces**. [14]

**Statut et réserve méthodologique importants :** il s'agit d'une prépublication, pas d'une preuve certifiée dans HOL4/Isabelle. Sa démonstration avance que des frontières de capture vérifiées suffisent à lever l'ambiguïté des points fixes. Or, **la cohérence WDL locale ne suffit pas, à elle seule, à exclure des cycles artificiellement étiquetés gagnant/perdant** ; une preuve correcte doit notamment assurer une propriété de progression/attracteur ou justifier pourquoi les composantes cycliques problématiques sont exclues. Une petite composante cyclique sans chemin forcé vers les frontières illustre le risque. Ce point demande une analyse mathématique indépendante avant de réutiliser son critère comme certificat. Par ailleurs, l'article rapporte des violations pour certains modèles intermédiaires : « vérificateur exécuté sur 517 finales » ne signifie pas que chaque modèle intermédiaire était initialement correct.

## 4. Quelles questions ont déjà été vérifiées ?

| Famille de questions | Références | Constat établi | Ce qui n'est **pas** établi par ces seules références |
|---|---|---|---|
| Classification exacte `KPK` | [1]–[4], [6] | Règles et stratégies `KPK` vérifiées dans des domaines explicites ; classification intégrale des positions *Noirs au trait* dans [2]. | Une preuve formelle HOL/Isabelle publiée pour **chaque formulation scolaire** du carré, de l'opposition et des cases clés. |
| Théorie de finales avec exceptions | [5], [7] | Vérification exhaustive d'assertions de Troïtski ; correction et exploration de la théorie existante. | Validité de toutes les maximes échiquéennes sous leur forme abrégée. |
| Règles qui garantissent une évaluation | [6] | Vérification générale de programmes/règles `KPK`, `KQKP`, `KQKQ` dans le domaine couvert. | Certification du code d'implémentation par assistant de preuve. |
| Base de finales symbolique fidèle aux règles | [10] | Résultats HOL4+BDD jusqu'à quatre pièces **sans pions**. | Une preuve `KPK` avec pions dans cette étude. |
| Correction d'une méthode de mat `KRK` | [11]–[13] | Obligations SAT, preuve totale Isabelle/HOL, puis généralisation aux plateaux `n × n`. | Transposition automatique à `KBNK` ou `KPK`. |
| Extraction de concepts humains depuis une table | [8], [9] | Arbres de décision et apprentissage de stratégies explicatives. | Exactitude de chaque règle apprise sans vérification supplémentaire. |
| Vérification structurée WDL par type de coup | [14] | Proposition de méthode et résultats expérimentaux déclarés en 2026. | Théorème mécanisé ou garantie d'unicité du point fixe sans hypothèses supplémentaires. |

**Conclusion historiographique :** le projet a de solides antécédents en validation exhaustive et en preuve formelle. Une revue de littérature ne permet pas d'affirmer que le **catalogue précis** de règles souhaité est inédit, ni qu'il a déjà été formellement certifié dans son intégralité.

## 5. Formalisation pertinente pour un moteur ROBDD

Notations :

- `V(x)` : position légale, avec tous les paramètres d'état nécessaires ;
- `T(x,y)` : coup légal de `x` vers `y` ;
- `W(x)`, `L(x)`, `D(x)` : résultat WDL exact (il faut choisir et documenter la perspective : camp au trait ou Blancs) ;
- `M_d(x)` : positions de DTM égal à `d` demi-coups ;
- `R(x)` : prédicat géométrique d'une règle ;
- `S(x,y)` : relation de coups prescrits par une règle.

### 5.1. Théorème de gain, perte ou nulle

Pour une règle qui prétend être toujours gagnante :

```text
ContreExemplesGain(x) = V(x) ∧ R(x) ∧ ¬W(x)
```

L'égalité à zéro constitue une vérification universelle sur **le domaine légal** ; sinon, on extrait un témoin (`sat_one`) convertible en FEN. Pour une règle censée caractériser *exactement* les positions gagnantes, vérifier les deux inclusions `R ⊆ W` et `W ⊆ R`, toujours sous `V`.

### 5.2. Théorème sur une stratégie

La correction d'une règle prescrivant des coups ne doit pas être confondue avec l'existence de *quelques* bons coups :

- **Légalité :** `S(x,y) ⇒ T(x,y)`.
- **Sûreté :** tous les coups proposés depuis le domaine de la règle conservent la valeur recherchée (WDL pour le joueur concerné).
- **Existence :** chaque position concernée admet au moins un coup proposé et correct, si la règle promet toujours une solution.
- **Progrès :** une stratégie censée gagner en temps fini doit fournir un **rang bien fondé décroissant** contre toutes les réponses autorisées de l'adversaire ; ne pas se contenter de tester une stabilité locale de WDL.

Une propriété d'optimalité DTM porte sur le successeur de **DTM `d-1`** (en demi-coups) sous jeu optimal : le gagnant minimise la durée, le défenseur choisit, parmi les défenses possibles, celles qui la maximisent. Pour une stratégie qui prétend seulement conserver le gain, l'égalité DTM stricte n'est pas nécessaire.

### 5.3. Défense et forteresse

Une règle de défense peut décrire un ensemble `I` de positions dont le défenseur sait conserver la nulle. Il faut contrôler, selon le joueur au trait :

1. lorsqu'il appartient à l'attaquant de jouer, **toutes** ses réponses légales restent dans un ensemble de positions nul ou conduisent à une frontière déjà certifiée nulle ;
2. lorsque le défenseur est au trait, **au moins une** réponse légale préserve cet ensemble ;
3. les positions terminales et les transitions entre classes matérielles sont traitées correctement.

Ce type d'invariant est plus proche d'un **certificat explicatif** que le seul test `R ⊆ D`.

### 5.4. Exemples de familles de théorèmes à formaliser

**`KPK` :** carré du pion (avec course libre et trait), cases clés (avec sécurité du pion et exceptions), opposition sous hypothèses géométriques précises, contrôle du coin contre un pion-tour. Il ne faut **pas** traduire des raccourcis pédagogiques (« roi dans le carré = nulle ») comme des équivalences universelles.

**`KBPvK` :** forteresse du mauvais fou avec pion-tour et roi défenseur dans le coin ; formaliser la couleur des cases, la position du roi et la sécurité du matériel.

**`KQvKP` :** classes de défense par pat ou pion avancé ; nécessité de préciser les rois et la dame avant d'affirmer une nulle.

**`KBNvK`, `KRvK`, `KBBvK` :** règles de technique de mat, existence de coups corrects et vérification d'une décroissance DTM ou d'un rang de stratégie.

## 6. Ce qu'un projet ROBDD pourrait apporter de distinctif

La contribution potentielle ne repose pas sur une nouveauté absolue de l'idée de validation. Elle tiendrait plutôt à la **composition systématique** des éléments suivants :

1. **Catalogue versionné et formalisé** de théorèmes échiquéens, avec source bibliographique, domaine, quantificateurs, orientation des couleurs et exceptions ;
2. **Compilation de prédicats** géométriques (`distance`, `colonne`, `case-clé`, `opposition`, `couleur du fou`, etc.) en ROBDD ;
3. **Vérification symbolique exacte** par inclusions, différences et images/préimages relationnelles ;
4. **Contre-exemples minimisés** et reproductibles en FEN, avec ligne de réfutation éventuelle ;
5. **Séparation** entre résultat WDL, coup correct, coup DTM-optimal, stratégie globale et invariant défensif ;
6. **Certificats indépendants** de l'algorithme qui a généré les tables (attestations de rang et invariants, ou obligations vérifiées dans HOL/Isabelle/Lean) ;
7. **Métriques de couverture et simplicité** des règles, pour distinguer un théorème exact mais marginal d'une règle générale utile.

### Architecture expérimentale minimale

```text
Énoncé / source historique
        ↓
Domaine + préconditions + conclusion formalisés
        ↓
Compilation vers ROBDD (positions ou couples source-destination)
        ↓
Comparaison aux tables WDL/DTM ou au modèle de transitions
        ├── ensemble vide  → preuve exhaustive relative au modèle
        └── non vide       → sat_one → FEN / coup / ligne de réfutation
        ↓
Certificat indépendant : invariant, rang, ou preuve HOL/Isabelle
```

**Point de vigilance :** la validité d'une preuve est relative aux règles codées. En particulier, répétition, compteur de demi-coups, promotion, prise en passant et transfert entre tables matérielles doivent être explicitement inclus ou exclus du modèle. Les tableaux WDL/DTM sans règle des 50 coups ne certifient pas automatiquement le résultat FIDE avec cette règle ; WDL, DTM et DTZ sont trois notions distinctes.

## 7. Questions de recherche encore pertinentes

- **Exactitude et lisibilité :** comment trouver la description géométrique la plus courte d'un grand ensemble WDL exact, sans perdre la garantie universelle ?
- **Synthèse de préconditions :** comment transformer automatiquement un contre-exemple en hypothèse additionnelle simple, puis certifier la règle renforcée ?
- **Stratégies explicatives :** comment prouver qu'un ensemble de règles permet toujours de choisir un coup gagnant, indépendamment de la défense ?
- **Certificats compacts :** quel format de preuve se vérifie sans refaire l'intégralité de la génération rétrograde ?
- **Quantification du domaine :** comment publier précisément les positions couvertes, les exceptions, les symétries légales et la définition du trait ?
- **Preuves indépendantes :** comment relier un ROBDD `c68` à une définition des échecs et à un petit vérificateur de certificats, en minimisant la base logicielle de confiance ?

**Positionnement recommandé :** un *framework de vérification et de certification de théorèmes échiquéens sur les finales*, plutôt qu'un simple nouveau générateur de tables ou une nouvelle méthode d'apprentissage de règles.

## 8. Bibliographie vérifiée

Les URL et DOI ci-dessous ont été contrôlés à partir de notices d'éditeurs, d'archives universitaires, de pages institutionnelles ou de textes publics. Lorsque seul le résumé était accessible, la description des résultats est volontairement limitée à ce que ce résumé confirme.

**[1]** Max Bramer (1982). « Machine-Aided Refinement of Correct Strategies for the Endgame in Chess ». *Advances in Computer Chess*, pp. 93–112. https://doi.org/10.1016/B978-0-08-026898-9.50011-5

**[2]** A. D. Shapiro et T. B. Niblett (1982). « Automatic Induction of Classification Rules for a Chess Endgame ». *Advances in Computer Chess*, pp. 73–92. https://doi.org/10.1016/B978-0-08-026898-9.50010-3

**[3]** Timothy B. Niblett (1982). *Validation of Machine-Oriented Strategies in Chess Endgames*. Thèse, université d'Édimbourg. https://era.ed.ac.uk/items/b19b3a70-2caf-48ba-8e07-76a5438f911e

**[4]** Alen David Shapiro (1984). *The Role of Structured Induction in Expert Systems*. Thèse, université d'Édimbourg. https://era.ed.ac.uk/items/7ed45fde-fc2d-494f-84dc-b2994a604437

**[5]** I. S. Herschberg, H. J. van den Herik, P. N. A. Schoo (1989). « Verifying and Codifying Strategies in the KNNKP(h) Endgame ». *ICCA Journal*, 12(3), pp. 144–154. https://doi.org/10.3233/ICG-1989-12304

**[6]** Wilhelm Barth et Stephan Barth (1992). « Validating a Range of Endgame Programs ». *ICCA Journal*, 15(3). https://doi.org/10.3233/ICG-1992-15303

**[7]** John Nunn (1993). « Extracting Information from Endgame Databases ». *ICCA Journal*, 16(4), pp. 191–200. https://doi.org/10.3233/ICG-1993-16402

**[8]** Michael Schlosser (1997). « Knowledge Discovery in Endgame Databases ». *Advances in Intelligent Data Analysis*, pp. 423–435. https://doi.org/10.1007/BFb0052859

**[9]** Matej Guid, Martin Možina, Aleksander Sadikov, Ivan Bratko (2010). « Deriving Concepts and Strategies from Chess Tablebases ». *Advances in Computer Games*, LNCS 6048, pp. 195–207 (communication ACG 2009). https://doi.org/10.1007/978-3-642-12993-3_18

**[10]** Joe Hurd (2005). « Formal Verification of Chess Endgame Databases ». *TPHOLs 2005 — Emerging Trends*. Texte : https://gilith.com/papers/chess.pdf

**[11]** Marko Maliković et Predrag Janičić (2013). « Proving Correctness of a KRK Chess Endgame Strategy by SAT-Based Constraint Solving ». *ICGA Journal*. https://doi.org/10.3233/ICG-2013-36203

**[12]** Filip Marić, Predrag Janičić, Marko Maliković (2015). « Proving Correctness of a KRK Chess Endgame Strategy by Using Isabelle/HOL and Z3 ». *CADE 2015*, LNCS. https://doi.org/10.1007/978-3-319-21401-6_17

**[13]** Predrag Janičić, Filip Marić, Marko Maliković (2019). « Computer-Assisted Proving of Combinatorial Conjectures Over Finite Domains: A Case Study of a Chess Conjecture ». *Logical Methods in Computer Science*, 15(1), article 34. https://doi.org/10.23638/LMCS-15(1:34)2019 — texte intégral : https://lmcs.episciences.org/5328/pdf

**[14]** Alexander Pavlov (2026). « Capture-Quiet Decomposition: A Verification Theorem for Chess Endgame Tablebases ». Prépublication arXiv, 9 avril 2026. https://arxiv.org/abs/2604.07907 — **résultats et preuve à confirmer indépendamment**.

### Documents d'accompagnement

- Poster de Joe Hurd sur la vérification de tables par BDD : https://joe.leslie-hurd.com/talks/tphols2005-poster.pdf
- Présentation institutionnelle de la publication CADE 2015 : https://research.matf.bg.ac.rs/handle/123456789/515
- Résumé institutionnel du travail de 2013 : https://research.matf.bg.ac.rs/handle/123456789/525
- Notice de l'article *Deriving Concepts and Strategies* : https://link.springer.com/book/10.1007/978-3-642-12993-3

---

*Cette revue privilégie les résultats explicitement documentés par les sources consultées. Elle n'affirme pas l'exhaustivité bibliographique et distingue les constats publiés des propositions méthodologiques destinées au moteur ROBDD.*
