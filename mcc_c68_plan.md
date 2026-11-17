# `c68` et le Model Checking Contest : spécification d'intégration

> **Objet :** transformer `c68`, moteur ROBDD de calcul symbolique, en vérificateur de réseaux de Petri et banc d'essai reproductible sur les instances du *Model Checking Contest* (MCC).
>
> **État du document :** plan d'implémentation, non code existant. Vérification des sources publiques : 16 novembre 2026.
>
> **Cible initiale :** réseaux de Petri places/transitions (P/T) **1-bornés**, catégorie **StateSpace**, puis blocages et propriétés de portée ; élargissement progressif aux réseaux k-bornés. L'objectif est d'obtenir une réponse **correcte ou explicitement inconnue**, jamais une réponse obtenue en tronquant silencieusement l'espace d'états.

## 0. Périmètre : disponible, manquant et priorité

`c68` sait déjà représenter des ensembles d'états, appliquer des opérations booléennes, faire `AndExists`, compter des affectations et exploiter plusieurs workers. Les tests Puissance 4 ne constituent toutefois **pas** encore un solveur de réseaux de Petri : il manque l'import de modèles, la sémantique exacte de leur marquage, la gestion des transitions potentiellement cycliques et toute l'infrastructure de benchmark.

| Composant | État | Priorité | Livrable vérifiable |
|---|---|---|---|
| Téléchargement des modèles/formules officiels | À créer | P0 | `mcc fetch 2026` + cache vérifié |
| Inventaire/manifest des instances | À créer | P0 | `mcc index`, liste consultable et filtrable |
| Parseur PNML P/T | À créer | P0 | AST validé de places, transitions, arcs, marquage |
| Interpréteur explicite de référence | À créer | P0 | BFS exact sur petits modèles, oracle local |
| Encodage P/T → variables ROBDD | À créer | P0 | état initial et `T_t(S,S')` corrects |
| Exploration symbolique jusqu'au point fixe | À adapter | P0 | ensembles atteignables, comptage, statistiques |
| Gestion des réseaux 1-bornés/k-bornés/non bornés | À créer | P0/P1 | vérification de bornes ou refus contrôlé |
| Lanceur local avec stratégies | À créer | P0 | `mcc run` et `mcc sweep` |
| Isolation temps/mémoire/CPU | À créer | P0 | arrêt, logs, statut sans corruptions |
| Validation contre résultats MCC | À créer | P0 | comparaisons + différences explicites |
| Interface `BenchKit_head.sh` | À créer | P1 | exécution conforme au Submission Kit officiel |
| Vérifications StateSpace / Deadlock | À créer | P0/P1 | deux examens correctement traités |
| Formules XML de propriétés MCC | À créer | P1 | parsing, AST, compilation des prédicats |
| CTL, bornes, LTL, réseaux colorés | Extensions | P2/P3 | prise en charge annoncée seulement après tests |

**Règle générale :** un examen non implémenté doit renvoyer « non pris en charge », une ressource épuisée « inconnu / timeout / OOM », et non `false` ou `0`.

---

## 1. Sources officielles et téléchargement des problèmes

### 1.1. Ce qui est réellement distribué

- Modèles P/T et modèles colorés sous forme de fichiers **PNML** (XML).
- Instances paramétrées appartenant à des familles de modèles ; éventuellement variantes P/T dépliées pour les modèles colorés.
- Fichiers de formules XML pour certains examens : accessibilité, CTL, LTL, etc.
- Archive des modèles et formules utilisés lors de l'édition 2026.
- Résultats et données de comparaison, notamment tableaux/CSV publiés.
- *Submission Kit* de l'édition et interface d'exécution BenchKit.
- Des informations supplémentaires peuvent être présentes dans les balises `toolspecific` : NUPN, propriétés génériques, métadonnées de bornitude.

**Sources vérifiées :**

- Archive 2026 des modèles/formules : `https://mcc.lip6.fr/2026/archives/INPUTS-2026.tar.gz`
- Page des modèles : `https://mcc.lip6.fr/2026/models.php`
- Résultats : `https://mcc.lip6.fr/2026/results.php`
- Submission Kit : `https://mcc.lip6.fr/2026/archives/SubmissionKit.tar.gz`
- Instructions : `https://mcc.lip6.fr/2026/cft.php`
- Documentation développeur : `https://mcc.lip6.fr/2026/developers.php`
- Autres éditions : `https://pnworld.hosted.lip6.fr/benchmarks.php`

Ces URLs sont des points d'accès constatés en 2026, **pas une API REST versionnée**. Il n'est pas établi que le MCC fournisse une API HTTP publique documentée pour requêter chaque instance séparément. Il faut donc créer **une API locale d'acquisition et d'indexation** sur la base des archives officielles, puis éventuellement un adaptateur pour d'autres dépôts.

### 1.2. Interface proposée

```sh
mcc sources list
mcc fetch --edition 2026 --models --formulas
mcc fetch --edition 2026 --verify
mcc index --edition 2026
mcc list --edition 2026 --kind pt --max-places 100
mcc show <instance-id>
mcc inspect <instance-id> --json
```

**Implémentation du téléchargeur :**

1. Un manifeste versionné associe `edition`, nom de l'archive, URL connue, format et éventuellement somme SHA-256 attendue si publiée.
2. Téléchargement via HTTPS, en fichier temporaire ; poursuite éventuelle des transferts si prise en charge ; limite de taille configurable.
3. Calcul de SHA-256, stockage du digest réel et de la provenance ; comparaison à une somme connue si disponible.
4. Extraction sécurisée : refuser chemins absolus, `..`, liens symboliques hors du répertoire cible, chemins dupliqués suspects ; appliquer des quotas de taille décompressée.
5. Répertoire d'extraction **immuable** identifié par digest ; ne jamais réécrire silencieusement une édition téléchargée.
6. Indexation des fichiers PNML, XML des formules, métadonnées et relation *famille → instances*.
7. Les erreurs HTTP, d'archive et de contenu invalide remontent comme états explicites.

Exemple de manifeste **interne proposé** (pas un schéma officiel) :

```json
{
  "edition": 2026,
  "archive_url": "https://mcc.lip6.fr/2026/archives/INPUTS-2026.tar.gz",
  "archive_sha256": null,
  "sha256_observed": "<calculé localement>",
  "downloaded_at": "<horodatage>",
  "instances_indexed": 0,
  "format_version": 1
}
```

**Ne pas supposer la structure interne du TAR avant inspection.** Les noms de répertoires, les chemins du `model.pnml` et des formules doivent être découverts à partir de l'archive et enregistrés dans le manifeste. L'interface BenchKit standardise certains noms dans son répertoire d'exécution, ce qui n'implique pas qu'ils soient identiques dans l'archive brute.

### 1.3. Catalogue local

Chaque entrée doit contenir au minimum :

```ocaml
type instance = {
  id : string;                 (* identifiant local stable *)
  edition : int;
  family : string;
  variant : string option;
  model_path : string;
  formula_paths : string list;
  pnml_kind : [ `PT | `Colored | `Unknown ];
  places : int option;
  transitions : int option;
  arcs : int option;
  boundedness_hint : [ `One_safe | `K_bounded of int | `Unknown ];
  source_sha256 : string;
}
```

Les renseignements déclaratifs (`boundedness_hint`) sont des **indices**, pas des théorèmes démontrés. S'ils servent à choisir un encodage, conserver leur provenance et la possibilité de les vérifier ou de les invalider.

---

## 2. Parseur PNML P/T

### 2.1. Sous-ensemble minimal

Implémenter un parseur XML véritable, par exemple en OCaml avec `xmlm`, puis construire un AST indépendant de la représentation XML. Pour les réseaux P/T :

- `net`, `page` (pages éventuellement multiples / hiérarchiques selon la variante du format) ;
- `place`, identifiant unique et `initialMarking` (entier naturel, zéro par défaut uniquement si la sémantique du profil le permet) ;
- `transition`, identifiant unique ;
- `arc` de place vers transition ou de transition vers place ;
- poids d'arc via `inscription`, valeur 1 par défaut dans le profil P/T applicable ;
- `toolspecific` conservé en métadonnées mais ignoré de façon contrôlée par le moteur de base ;
- espaces de noms XML et entités traités de façon sûre ;
- gestion des noms textuels sans les confondre avec les ID.

Un arc P/T relie une place et une transition ; refuser ou signaler les arcs non conformes. Détecter ID dupliqués, références inexistantes, poids négatifs, dépassements d'entiers et types de réseaux non pris en charge. Fusionner correctement les poids de plusieurs arcs lorsque le profil le permet, sans les écraser.

### 2.2. AST normalisé

```ocaml
type place_id = int
type transition_id = int

type place = {
  id : string;
  initial_tokens : Z.t;
}

type transition = {
  id : string;
  pre  : (place_id * Z.t) array;  (* jetons consommés *)
  post : (place_id * Z.t) array;  (* jetons produits *)
}

type net = {
  places : place array;
  transitions : transition array;
  source : string;
}
```

Les `Z.t` garantissent que le parseur ne tronque pas les valeurs du PNML ; l'encodeur peut ensuite vérifier qu'elles tiennent dans le domaine borné choisi.

### 2.3. Sémantique indispensable

Pour un marquage `m : place -> ℕ` et une transition `t` :

```text
enabled(t,m) := pour toute place p, m[p] >= pre[t,p]
fire(t,m)[p] := m[p] - pre[t,p] + post[t,p]
```

- Les transitions sont **atomiques**.
- Les places non affectées gardent leur nombre de jetons.
- Une boucle place → transition → même place est licite : vérifier l'activation avec `pre`, puis appliquer le delta `post-pre`.
- Plusieurs transitions peuvent mener au même état : `Post` prend une **union d'ensembles**, pas un multiensemble de chemins.
- Les réseaux peuvent avoir des **cycles**, contrairement au Puissance 4 ; il faut un point fixe.

### 2.4. Tests du parseur

Petits fichiers PNML construits localement : transition simple, boucle, transition sans entrée, transition sans sortie, arcs pondérés, ID dupliqué, place absente, espace de noms, pages multiples, marquage initial élevé, fichier malformé, réseau coloré non pris en charge.

Vérifier en particulier les transitions à précondition nulle : elles peuvent être toujours activables et rendre certains réseaux non bornés.

---

## 3. Interpréteur explicite de référence (oracle local)

**Avant d'optimiser les ROBDD, créer un interpréteur BFS indépendant du moteur symbolique.** Il sert à vérifier la sémantique des transitions, les bornes, les comptages et les témoins.

```ocaml
val enabled : net -> marking -> transition_id -> bool
val fire    : net -> marking -> transition_id -> marking option
val bfs     : net -> max_states:int -> explicit_result
```

Sorties : marquages atteignables, nombre d'états, transitions activables, blocages, trace d'accès à un état, indicateur de dépassement de limite.

Faire tourner le moteur explicite et le moteur ROBDD sur les mêmes petites instances ; convertir chaque état symbolique énuméré en marquage concret et comparer **égalité des ensembles**, pas seulement cardinalité. Introduire aussi des tests de `Pre`/`Post` sur toutes les affectations des micro-modèles.

---

## 4. Encoder un marquage P/T dans `c68`

### 4.1. Cas 1-borné : première cible

Une place `p` possède `x_p ∈ {0,1}`. Un état du réseau est un vecteur de bits ; la relation `T_t(x,x')` représente un tir de `t`.

Pour des places 1-bornées, encoder :

```text
T_t(x,x') = Enabled_t(x)
          ∧ (x' = x - pre_t + post_t)
          ∧ Domain(x)
          ∧ Domain(x')
```

Il faut explicitement traiter la création éventuelle de 2 jetons : si le modèle est annoncé 1-borné mais qu'un tir conduit à 2, **ne pas supprimer cette transition silencieusement**. Cela fausserait le calcul et notamment la propriété `OneSafe`.

Deux options :

- borne **démontrée** : calculer sur le domaine borné ; tout successeur hors domaine est impossible depuis les états atteignables ;
- borne **supposée** : détecter un successeur débordant, signaler `BOUND_EXCEEDED` et recommencer avec une représentation suffisamment large, ou répondre `UNKNOWN`.

La borne n'est pas un détail d'implémentation : elle fait partie de l'hypothèse de correction.

### 4.2. Cas k-borné

Pour une place dont la borne prouvée est `k[p]` :

\[
b_p=\lceil\log_2(k[p]+1)\rceil.
\]

Encoder l'entier sur `b_p` bits et définir le domaine valide `0 ≤ p ≤ k[p]`. Lors d'un tir, appliquer l'addition/soustraction sans débordement : le résultat de l'arithmétique machine tronquée ne doit jamais remplacer le résultat mathématique.

Tester différentes bases :

1. **Binaire ordinaire** : nombre réduit de variables, transitions arithmétiques parfois complexes.
2. **One-hot** : davantage de variables, contraintes locales parfois plus simples.
3. **NUPN / encodage par groupe exclusif** : exploiter les unités mutuellement exclusives décrites dans `toolspecific`, uniquement si leur sémantique est validée.

Pour un réseau **non borné**, un ROBDD sur un nombre fini de bits ne fournit pas en général un calcul exact de l'espace d'états. Ne pas inventer de borne à partir du nombre de places ou de la taille du fichier.

### 4.3. Ordre des variables et feuilles 64 bits

Ton backend possède des feuilles terminales contenant une table de vérité sur six variables. L'ordre des variables doit donc faire partie du **plan de résolution**, pas d'un détail fixé dans le parseur.

Ordres à mesurer :

- `interleaved`: `p0, p0', p1, p1', ...`, utile pour les identités `p=p'` ;
- `place-blocks`: grouper les bits de chaque place avec leur image ;
- `nupn`: regrouper les variables par unité NUPN ;
- `interaction`: placer à proximité les places souvent utilisées ensemble dans les mêmes transitions ;
- `leaf-6`: conserver six bits corrélés en fin d'ordre pour tirer parti des feuilles `uint64_t` ;
- `hybrid`: blocs locaux pour le réseau, tout en maintenant les couples source/destination suffisamment proches.

Mesurer séparément taille des BDD `Reach`, taille des `T_t`, coût de `AndExists`, nombre de nœuds temporaires et coût des renommages.

### 4.4. Partitionnement de la relation

Ne pas matérialiser systématiquement :

\[T=\bigvee_{t\in Transitions}T_t.\]

Le réseau peut contenir des milliers de transitions. Stocker les préconditions et mises à jour **sous forme sparse** et construire :

- des relations `T_t` individuelles seulement si rentables ;
- des groupes `T_G` de transitions locales ;
- ou des opérateurs `post_t` procéduraux qui modifient seulement les variables touchées.

Pour une transition dont la grande majorité des places ne change pas, construire explicitement toutes les égalités d'identité n'est pas toujours la meilleure option. Tester `AndExists` relationnel contre un opérateur spécialisé de mise à jour locale.

---

## 5. Algorithmes symboliques et stratégies sélectionnables

### 5.1. StateSpace : point fixe exact

`Reach` est l'ensemble cumulatif des états atteignables, et `Frontier` la dernière couche nouvelle :

```text
Reach := Initial
Frontier := Initial
while Frontier != ∅:
    Next := Post(Frontier)
    New := Next \ Reach
    Reach := Reach ∪ New
    Frontier := New
return Reach
```

Cette variante BFS est adaptée aux réseaux cycliques, car `New` évite de retraiter indéfiniment les mêmes états. Une autre stratégie peut utiliser `Post(Reach)` et la saturation ; **la terminaison de l'algorithme exact suppose un espace atteignable fini**.

Pour un modèle réellement non borné, l'algorithme ne termine pas en général ; appliquer des limites explicites et remonter `UNKNOWN` sans présenter un préfixe comme le résultat complet.

`count(Reach)` donne le nombre de marquages représentés, sous réserve que l'encodage soit injectif et que le domaine pris en compte soit exactement celui attendu.

### 5.2. Stratégies à mettre en concurrence

| Stratégie | Idée | Critère de déclenchement plausible |
|---|---|---|
| `bfs-global` | Une seule relation de transition globale | Petits modèles, très peu de transitions |
| `bfs-partitioned` | `Post` par transition ou groupe puis union | Transitions locales, réseau modérément grand |
| `bfs-frontier` | Ne calculer les successeurs que des nouveaux états | Cycles nombreux, bonne réutilisation des fronts |
| `saturation` | Appliquer localement les transitions jusqu'à stabilisation par groupe/niveau | Forte structure locale, interactions limitées |
| `event-local` | Mise à jour sans relation globale explicite | Beaucoup de places non modifiées par chaque transition |
| `bounded-binary` | Encodage binaire des places à k jetons | Grandes bornes, arithmétique raisonnable |
| `onehot` | Encodage one-hot des comptes | Petites bornes, transitions très locales |
| `nupn-grouped` | Exploiter les unités NUPN | Décomposition NUPN présente et validée |

**Saturation n'est pas un simple ordre différent des appels `Post`.** Elle demande une infrastructure de produit local/récursif et un protocole de point fixe par niveaux. À prévoir après une BFS correcte.

### 5.3. Sélection automatique de stratégie : planificateur

Entrées :

- `#places`, `#transitions`, `#arcs` ;
- nombre de places touchées par transition, degré moyen/maximal, recouvrement des supports ;
- `1-safe` ou bornes **prouvées / fournies / inconnues** ;
- présence de NUPN ;
- distribution des poids d'arcs ;
- type d'examen demandé ;
- budget mémoire, nombre de workers, temps limite ;
- caractéristiques du backend `c68` : taille des caches, coût actuel de `AndExists`, 6 variables terminales.

Proposition :

```ocaml
type strategy =
  | Bfs_global
  | Bfs_partitioned of { group_size : int }
  | Bfs_frontier of { group_size : int }
  | Event_local
  | Saturation

type encoding = Binary | One_hot | Nupn_grouped

type plan = {
  encoding : encoding;
  strategy : strategy;
  variable_order : string;
  workers : int;
  ram_limit_bytes : int64;
  cache_limit_bytes : int64;
  timeout_seconds : int;
  justification : string list;
}
```

Le planificateur commence avec des règles **déterministes et observables** ; aucun réglage appris n'est requis au départ.

Exemple de politique initiale :

1. Rejeter les formats/propriétés non pris en charge et les bornes inconnues non vérifiables.
2. Préférer une relation globale pour un modèle minuscule, sinon des transitions partitionnées.
3. Grouper les transitions selon les supports de places touchées, sans oublier celles qui ne changent aucun bit.
4. Préférer un ordre entrelacé source/destination ; tester d'autres ordres lorsque plusieurs transitions partagent fortement un ensemble de places.
5. Réserver à `c68` un budget total incluant nœuds, caches, temporaires et processus OCaml ; limiter les caches **en fonction du budget résiduel**, pas à 50 Gio fixes.
6. En mode expérimental, comparer plusieurs plans sur le même modèle ; ne jamais prendre un résultat partiel pour une solution.

### 5.4. Pivot et sauvegarde

Un lanceur peut tester plusieurs plans sur des instances séparées. Pour pivoter au sein d'une même exécution, il faut pouvoir :

- convertir le ROBDD de `Reach` dans le nouvel encodage, **ou** reprendre depuis un checkpoint explicite / réexécuter ;
- garantir que le nouvel espace d'états représente exactement le même modèle ;
- ne pas mélanger des nœuds issus de gestionnaires/ordres différents ;
- conserver l'identité du modèle et de ses formules dans les checkpoints.

Pour la première version, préférer des **runs indépendants** de stratégies plutôt qu'un changement d'encodage à chaud.

---

## 6. Examens MCC : ordre d'implémentation

Le MCC 2026 distingue les examens ci-dessous. Ne pas annoncer toute une catégorie comme supportée parce qu'un seul prédicat est implémenté.

| Examen officiel | Signification opérationnelle | État visé |
|---|---|---|
| `StateSpace` | Taille de l'ensemble atteignable | P0 |
| `ReachabilityDeadlock` | Accessibilité d'un marquage sans transition activable | P1 |
| `OneSafe` | Vérifier que les marquages atteignables restent 1-bornés | P1 ; attention au choix de borne |
| `UpperBounds` | Bornes de jetons dans des places / expressions | P2 |
| `QuasiLiveness` | Possibilité de tirer certaines transitions dans au moins un état atteignable | P2 |
| `StableMarking` | Propriétés de stabilité de places | P2, selon définition officielle |
| `Liveness` | Vivacité des transitions sur tous les comportements pertinents | P3 |
| `ReachabilityCardinality` | Formules de portée sur les nombres de jetons | P1/P2 |
| `ReachabilityFireability` | Formules de portée sur l'activabilité | P1/P2 |
| `CTLCardinality` | Formules CTL sur les jetons | P3 |
| `CTLFireability` | Formules CTL sur les transitions | P3 |
| `LTLCardinality` | Formules LTL sur les jetons | P3 |
| `LTLFireability` | Formules LTL sur les transitions | P3 |

Pour les définitions formelles, la sémantique de leurs quantificateurs et le **format des verdicts**, se référer au Submission Kit ; le tableau ci-dessus décrit seulement le périmètre technique.

### 6.1. Deadlock

Pour un état `s` :

\[Deadlock(s)=\bigwedge_{t}\neg Enabled_t(s).\]

Un deadlock atteignable existe si :

\[Reach\land Deadlock\ne\bot.\]

Extraire avec `sat_one` un marquage concret et, si possible, une trace de l'état initial à ce marquage. Tester des réseaux avec deadlocks et des réseaux où chaque marquage atteint possède au moins une transition activable.

### 6.2. Propriétés d'accessibilité

Le parseur de formules XML devra représenter les comparaisons de compteurs, les booléens, les expressions arithmétiques effectivement permises par le profil et les prédicats d'activabilité. Éviter une interprétation laxiste de XML inconnu.

```ocaml
type property_result =
  | True
  | False
  | Unknown of string
  | Unsupported of string
```

Pour une propriété existentielle `EF φ`, une fois `Reach` connu :

\[EF\,\phi\ \iff\ Reach\land\phi\ne\bot.\]

Pour une propriété universelle de sûreté `AG φ` depuis l'initial :

\[AG\,\phi\ \iff\ Reach\land\neg\phi=\bot.\]

Pour CTL général, ajouter `Pre` et des points fixes adaptés. Pour LTL, construire ensuite une vérification par automate de Büchi et cycles acceptants ; ne pas confondre LTL avec une simple recherche d'états.

---

## 7. Lanceur de benchmarks et expérience reproductible

### 7.1. CLI proposé

```sh
mcc run <instance-id> --exam StateSpace --strategy auto \
  --workers 4 --memory 16GiB --timeout 3600

mcc run <instance-id> --exam ReachabilityDeadlock \
  --strategy bfs-partitioned --encoding binary

mcc sweep --edition 2026 --exam StateSpace \
  --filter 'pt && places <= 100' \
  --strategies bfs-global,bfs-partitioned,bfs-frontier \
  --workers 1,4 --memory 16GiB --timeout 3600

mcc compare --runs results/ --reference official-2026
mcc report --runs results/ --format markdown,csv
```

La syntaxe exacte de `--filter` est **une proposition pour l'outil à écrire**, pas une CLI MCC existante.

### 7.2. Pipeline d'un run

```text
Archive téléchargée et vérifiée
         │
         ▼
Instance + formule indexées
         │
         ▼
PNML + formule -> AST validé
         │
         ▼
Analyse statique (bornes, supports, NUPN)
         │
         ▼
Plan : encodage + ordre + stratégie + ressources
         │
         ▼
Compilation du modèle vers c68
         │
         ▼
Calcul sous limite temps/RAM/CPU
         │
         ▼
Vérification locale + verdict/UNKNOWN
         │
         ▼
Résultat JSON + CSV + journaux + témoins éventuels
         │
         ▼
Comparaison aux résultats MCC / autres solveurs
```

### 7.3. Limites de ressources et isolation

L'édition MCC 2026 a utilisé des machines virtuelles disposant de **16 Go de RAM**, d'une limite de **1 heure par examen**, et une configuration allant typiquement jusqu'à **4 cœurs** pour les outils parallèles. Les exécutions hors concours peuvent utiliser une configuration différente, mais doivent être étiquetées comme telles.

Sous Debian, utiliser `systemd-run --scope`/cgroups v2 ou une autre isolation de ressources mesurant réellement la mémoire du processus et de ses enfants. `ulimit -v` ne remplace pas à lui seul une limite RSS/cgroup. Forcer un timeout, puis un arrêt propre et, si nécessaire, tuer tout le groupe de processus.

Enregistrer :

- durée murale ; temps CPU agrégé ; nombre de workers et affinité CPU ;
- pic mémoire du **groupe de processus** et pic RSS observé ;
- limite mémoire et politique de cache ;
- nombre d'itérations, niveaux de frontière, profondeur maximale si calculée ;
- nœuds vivants, nœuds temporaires, GC, caches `And` et `AndExists`, hits/misses/évictions ;
- temps séparés du **parsing**, de la compilation, de la **résolution**, des **comptages** et des **diagnostics** ;
- machine et version du code (commit Git, options de compilation, version OCaml).

**Leçon tirée des benchmarks `c68` :** `count` et `count_nodes` peuvent représenter une part majeure du temps. Les diagnostics doivent être désactivables et mesurés séparément pour ne pas fausser le classement des stratégies.

### 7.4. Résultat structuré

Schéma JSON local proposé :

```json
{
  "instance": "<id>",
  "edition": 2026,
  "model_sha256": "<digest>",
  "exam": "StateSpace",
  "strategy": "bfs-partitioned",
  "encoding": "binary",
  "variable_order": "interleaved",
  "status": "SOLVED",
  "answer": {"reachable_markings": "<entier décimal exact>"},
  "wall_seconds": null,
  "cpu_seconds": null,
  "peak_memory_bytes": null,
  "peak_nodes": null,
  "workers": 4,
  "timeout_seconds": 3600,
  "memory_limit_bytes": 17179869184,
  "commit": "<git-sha>"
}
```

`status` doit distinguer au minimum `SOLVED`, `UNSUPPORTED`, `TIMEOUT`, `OUT_OF_MEMORY`, `BOUND_EXCEEDED`, `INVALID_INPUT`, `INTERNAL_ERROR`. Écrire un fichier final atomiquement ; garder stdout/stderr séparés du JSON. Les champs `null` ne sont pas des mesures observées.

### 7.5. Campagne et comparaison

- Corpus d'intégration minuscule : dizaines de petits PNML validés par l'oracle explicite.
- Corpus d'intégration réel : quelques familles P/T de petite taille du MCC.
- Échantillon de benchmark équilibré : plusieurs tailles par famille, pas uniquement les cas faciles.
- Comparaison des stratégies à même limite mémoire et CPU.
- Répétitions des expériences, enregistrement des paramètres et du niveau de bruit.
- Ne pas transformer une réponse `UNKNOWN` en score négatif ou en « faux ».
- En cas de désaccord avec le résultat de référence, générer un témoin ou une vérification indépendante ; la « réponse majoritaire » du MCC n'est pas en soi une preuve mathématique.
- Établir un rapport par *famille* et *instance* : `SOLVED`, timeout, RAM, vitesse relative et erreurs, pas seulement un classement total.

---

## 8. Compatibilité officielle BenchKit / soumission

À ne pas mélanger avec la CLI locale : le MCC exécute les outils via un protocole de soumission décrit dans son kit.

Des wrappers existants montrent un point d'entrée `BenchKit_head.sh` utilisant des variables telles que :

```sh
export BK_EXAMINATION=StateSpace
export BK_TIME_CONFINEMENT=3600
export BK_MEMORY_CONFINEMENT=16384
export BK_BIN_PATH=/home/mcc/BenchKit/bin/
# BK_INPUT dépend de l'adaptateur et de son contrat exact.
```

Les wrappers historiques utilisent un répertoire contenant `model.pnml`, une formule XML selon l'examen et parfois un marqueur de modèle coloré. **Ne pas déduire l'interface complète ni le format du verdict de ces exemples : lire et exécuter le Submission Kit 2026.**

À créer :

1. `BenchKit_head.sh` qui initialise l'environnement et appelle le binaire `c68-mcc`.
2. `SupportedExamination.txt` exact, sans publicité mensongère de fonctionnalités.
3. Conversion des arguments, chemins et variables BenchKit vers l'API interne.
4. Adaptateur des **verdicts imprimés** au format exigé par le kit.
5. Installation autonome dans une VM Linux conforme, sans dépendance réseau à l'exécution.
6. Tests avec les exemples du kit, puis contre un wrapper reconnu comme ITS-Tools-MCC.

Sources de référence :

- `https://mcc.lip6.fr/2026/archives/SubmissionKit.tar.gz`
- `https://github.com/yanntm/ITS-Tools-MCC`
- `https://github.com/yanntm/MCC-drivers`

---

## 9. Architecture logicielle adaptée à OCaml + `c68`

Proposition de projet `dune` :

```text
mcc-c68/
├── dune-project
├── lib/
│   ├── mcc_source/             # registre URL, download, SHA-256, archives
│   ├── mcc_index/              # catalogue local, familles, instances
│   ├── pnml/                   # XML -> AST P/T validé
│   ├── pn_semantics/           # enabled/fire, moteur explicite de référence
│   ├── pn_analysis/            # bornes, supports, composantes, NUPN
│   ├── pn_to_bdd/              # encodage, transitions, variable ordering
│   ├── symbolic/               # Post, Pre, BFS, saturation éventuelle
│   ├── mcc_properties/         # formules XML et examens
│   ├── scheduler/              # sélection automatique de stratégie
│   ├── experiment/             # orchestration, isolation, journaux, résultats
│   └── c68_bindings/           # interface vers le moteur ROBDD C
├── bin/
│   ├── mcc_cli.ml
│   └── mcc_worker.ml           # sous-processus exécutant 1 run isolé
├── compat/
│   └── BenchKit_head.sh
├── test/
│   ├── pnml_fixtures/
│   ├── explicit_vs_symbolic/
│   ├── benchmark_regressions/
│   └── property_fixtures/
├── manifests/
│   └── sources.json
├── scripts/
│   └── reproduce.sh
└── results/                     # ignoré par git
```

Séparation recommandée :

- OCaml : parsing, analyse statique, choix des stratégies, enchaînement des examens et reporting.
- C `c68` : ROBDD, caches, `AndExists`, parallélisme interne et GC.
- Un **processus distinct par benchmark** : permet d'appliquer des limites, de repartir d'un gestionnaire propre et d'éviter les interférences de caches entre deux essais.
- Les threads C qui n'utilisent pas le runtime OCaml n'ont pas besoin d'entrer dans le runtime ; la frontière FFI doit rester explicite.

---

## 10. Plan de développement et critères de validation

### Phase A — Données et sémantique (P0)

- [ ] Télécharger et figer au moins une archive officielle avec SHA-256 et provenance.
- [ ] Indexer familles, instances, modèles, formules et sous-types PNML.
- [ ] Parser le sous-ensemble P/T ciblé ; détecter les modèles non pris en charge.
- [ ] Construire `enabled`/`fire` et un explorateur explicite de référence.
- [ ] Valider les arcs pondérés, boucles, transitions toujours activées et erreurs d'entrée.

**Critère :** petits modèles PNML interprétés exactement et tests de régression déterministes.

### Phase B — StateSpace symbolique (P0)

- [ ] Compiler un modèle 1-borné validé vers ROBDD.
- [ ] Construire `Initial`, `Post` et `Reach`.
- [ ] Tester BFS avec relation globale et relations partitionnées.
- [ ] Valider l'égalité des ensembles contre le solveur explicite.
- [ ] Compter les marquages avec une convention de domaine documentée.
- [ ] Détecter les sorties de borne et refuser les conclusions non garanties.

**Critère :** résultats exacts sur le corpus local et plusieurs instances P/T officielles ; aucun mauvais résultat masqué par un dépassement de borne.

### Phase C — Lanceur comparatif (P0)

- [ ] Implémenter `mcc run`, `mcc sweep`, `mcc compare`.
- [ ] Lancer chaque essai dans un sous-processus isolé, avec timeout/RAM/CPU.
- [ ] Enregistrer JSON, CSV, stdout/stderr et paramètres complets.
- [ ] Séparer les temps du solveur et les diagnostics.
- [ ] Comparer aux références publiées, avec gestion des discordances.

**Critère :** une seule commande reproduit une campagne et produit un rapport permettant de comparer les stratégies.

### Phase D — Examens utiles et performances (P1)

- [ ] `ReachabilityDeadlock` + extraction d'un marquage témoin.
- [ ] `OneSafe` avec détection de sortie du domaine 1-borné.
- [ ] Parseur de formules XML de portée.
- [ ] Planificateur simple guidé par les supports des transitions.
- [ ] Stratégies `event-local`, ordre NUPN et saturation expérimentale.
- [ ] Adaptateur BenchKit valide et testé avec le kit officiel.

**Critère :** plusieurs examens MCC officiellement acceptés, sans écart de verdict sur les cas de référence confirmés.

### Phase E — Extensions de recherche (P2/P3)

- [ ] Inférence ou preuve de bornes (invariants de places / analyse structurelle).
- [ ] Réseaux k-bornés et alternatives binaires/one-hot.
- [ ] CTL et points fixes temporels.
- [ ] Réseaux colorés via dépliage vérifié ou convertisseur externe fiable.
- [ ] Réductions structurelles, ordre dynamique, NUPN, saturation.
- [ ] LTL et analyse des cycles acceptants.
- [ ] Étude expérimentale publiée des cas où les feuilles 64 bits et `AndExists` font gagner/perdre.

**Critère :** progrès mesurables par familles de modèles et comparaisons reproductibles, sans revendication de correction au-delà des profils réellement implémentés.

---

## 11. Risques techniques à traiter dès le début

1. **Troncature de marquage.** Une place supposée 1-bornée peut en réalité contenir deux jetons ; sinon les états sont omis et les propriétés faussées.
2. **Réseaux non bornés.** Pas de complétude du BFS sur un ROBDD fini sans borne prouvée ou technique spéciale.
3. **Transitions simultanées mal encodées.** Une transition Petri est atomique et toutes les places non affectées sont conservées.
4. **Formules d'un examen interprétées partiellement.** Une grammaire inconnue doit produire `UNSUPPORTED`, non une valeur par défaut.
5. **Relation globale gigantesque.** Ne pas créer `OR(T_0, ..., T_n)` sans vérifier l'effet sur la mémoire.
6. **Explosion des caches à plusieurs workers.** Maintenir une limite mémoire globale et observer les effets de contention.
7. **Diagnostics coûteux.** Déporter `count_nodes` et comptages exhaustifs hors des portions chronométrées si non nécessaires.
8. **Mauvaise comparabilité.** La machine locale 96 Gio n'est pas la VM officielle 16 Go ; publier les deux séries séparément.
9. **Archivage non reproductible.** Figer les digests, versions des outils, paramètres et répertoires des instances.
10. **Résultats MCC potentiellement disputés.** Une majorité n'est pas une preuve ; valider indépendamment les désaccords.

---

## 12. Corpus initial à privilégier

Pour commencer, sélectionner des **petites instances P/T** plutôt que des réseaux colorés complexes ou des réseaux de dizaines de milliers de places. Quelques familles officielles adaptées à une progression fonctionnelle :

- `TwoPhaseLocking` : modèle de petite taille, utile pour propriétés de concurrence et deadlock ;
- `SmallOperatingSystem` : modèle compact ;
- `CircularTrains` : famille paramétrée pour tester la croissance ;
- `Philosopher` / réseaux de philosophes : intérêt des cycles et blocages, après inspection des instances disponibles ;
- `Peterson`, `Dekker`, `Szymanski` : protocoles d'exclusion mutuelle, si versions P/T et tailles compatibles ;
- `NQueens` : intérêt historique par rapport aux expériences ROBDD existantes.

**Ne pas inférer à partir d'un nom de modèle qu'il est 1-borné.** Filtrer les instances réelles après analyse PNML et des métadonnées de la collection.

---

## 13. Résultat cible : minimum viable scientifique

La première version réellement utile est plus restreinte qu'un concurrent MCC complet :

> **Importer des modèles P/T bornés, les encoder exactement dans `c68`, calculer l'ensemble atteignable et son cardinal, détecter les deadlocks, comparer différentes stratégies de propagation sous les mêmes ressources et vérifier les réponses sur un corpus de référence.**

Cela suffit déjà pour une expérience sérieuse sur l'ordre des variables, les feuilles `uint64_t`, la partition des transitions, `AndExists` et les caches multicœurs.

Il ne faut **pas** implémenter CTL, LTL, réseaux colorés et un ordonnanceur adaptatif complexe avant que `StateSpace` soit correct, reproductible et instrumenté.

---

## 14. Références et ressources

1. MCC 2026, modèles : https://mcc.lip6.fr/2026/models.php
2. MCC 2026, résultats et archives : https://mcc.lip6.fr/2026/results.php
3. MCC 2026, appel à outils et limites : https://mcc.lip6.fr/2026/cft.php
4. MCC 2026, ressources développeurs : https://mcc.lip6.fr/2026/developers.php
5. MCC 2026, archive des entrées : https://mcc.lip6.fr/2026/archives/INPUTS-2026.tar.gz
6. MCC 2026, Submission Kit : https://mcc.lip6.fr/2026/archives/SubmissionKit.tar.gz
7. Collection de benchmarks Petri Nets : https://pnworld.hosted.lip6.fr/benchmarks.php
8. PNML, description du format : https://www.pnml.org/
9. ITS-Tools-MCC, exemple de wrapper BenchKit : https://github.com/yanntm/ITS-Tools-MCC
10. MCC-drivers, autres exemples d'adaptateurs : https://github.com/yanntm/MCC-drivers
11. Outil `mcc` de dépliage des réseaux colorés vers P/T : https://github.com/dalzilio/mcc

**Note documentaire :** ce document définit les APIs `mcc fetch`, `mcc run`, `mcc sweep`, le catalogue JSON et la structure Dune comme **propositions d'implémentation**, et non comme interfaces déjà offertes par les organisateurs. Le protocole de soumission exact devra être validé avec le kit téléchargé.
