# Algorithmes d'exploration symbolique pour MCC avec `c68`

**Statut :** spécification de conception — 17 novembre 2026  
**Cible :** réseaux de Petri bornés du Model Checking Contest (MCC), ROBDD `c68`, OCaml + backend C  
**Périmètre :** compilation des transitions locales, calcul de l'ensemble atteignable, sélection de stratégies, ordres des variables, validation et mesure.

> Objectif : rendre l'algorithme d'exploration interchangeable, sans réécrire le parseur PNML ni les primitives ROBDD. Le premier backend doit traiter correctement des réseaux **prouvés 1-bornés** ; les réseaux k-bornés sont une extension distincte. Une transformation locale n'est pas automatiquement applicable à tout réseau PNML.

## 1. Résumé des décisions

1. Compiler chaque transition élémentaire en une **transformation locale**, plutôt que construire systématiquement une relation globale sur `S × S'`.
2. Pour les transitions à affectations indépendantes des anciennes valeurs écrasées, utiliser directement :

   \[
   \operatorname{Post}_t(P)=A_t\land\exists_{V_t}(P\land C_t).
   \]

3. Conserver `Post_t` comme interface commune aux stratégies : **BFS-frontier**, **point fixe global**, **chaining**, **worklist incrémentale**, **groupes d'événements**, puis **saturation**.
4. Séparer la saturation *par blocs* (prototype réalisable au-dessus de `Post_t`) de la **saturation locale récursive de Ciardo** (nouvel algorithme exigeant un accès structuré aux niveaux et aux sous-graphes).
5. Mesurer le **temps de résolution hors diagnostics** : sur `c68`, `count` et `count_nodes` peuvent dominer les expériences.
6. Choisir une stratégie à partir d'un profil structurel, puis éventuellement d'un *pilotage court*, sans altérer la sémantique.
7. Comparer chaque stratégie à un explorateur explicite indépendant sur de petites instances ; fournir des témoins pour les divergences.

## 2. Notation, sémantique et conditions de correction

Soit `X = {x0, ..., x(n-1)}` l'ensemble des variables **d'état**. Un ROBDD `P(X)` représente un ensemble d'états. Les mêmes identifiants de variables sont réutilisés avant et après l'application d'une transition : aucune duplication globale des variables d'état n'est nécessaire pour les mises à jour locales.

Une transformation simple est un triplet :

- `C_t(X)` : précondition évaluée sur **l'état avant** le coup ;
- `V_t ⊆ X` : variables dont l'ancienne valeur est écrasée ;
- `A_t(X)` : contrainte décrivant **leurs nouvelles valeurs** ; les variables hors de `V_t` continuent à désigner les anciennes valeurs conservées.

Formule :

\[
\boxed{\operatorname{Post}_t(P)=A_t\land\exists_{V_t}(P\land C_t)}
\]

### Hypothèses impératives

- `A_t` ne doit **pas** dépendre de l'ancienne valeur d'une variable de `V_t` : après quantification, cette information a disparu. `A_t` peut dépendre des valeurs *conservées* des variables hors de `V_t`, ainsi que des variables écrasées interprétées cette fois comme **sorties**.
- Pour une mise à jour déterministe, les contraintes `A_t` doivent fixer un unique vecteur de nouvelles valeurs sur `V_t`, pour chaque état conservé admissible. Les affectations non déterministes sont possibles, mais doivent être explicitement voulues.
- Si `V_t` est vide, `Post_t(P)=P ∧ C_t ∧ A_t` : l'événement ne change pas l'état. Un tel événement ne crée aucun successeur distinct ; sa prise en compte dans certaines propriétés temporelles peut toutefois rester nécessaire.
- Les fonctions `C_t` et `A_t` doivent être cohérentes avec la **sémantique de PNML retenue** : réseau P/T ordinaire, arcs pondérés, éventuels arcs spécialisés et règles de capacité. Ne pas appliquer silencieusement une interprétation « 1-safe » à un réseau non démontré borné.
- La formule calcule un ensemble de successeurs **exact** dans le domaine de l'encodage, sans énumération explicite des états.

### Exemples simples

Pour `p → q`, avec la précondition explicite `p=1, q=0`, `p` et `q` écrasés :

```text
C = p ∧ ¬q
V = {p, q}
A = ¬p ∧ q
Post(P) = And(AndExists(P, C, {p,q}), A)
```

Pour une transition qui teste `r` mais laisse `r` inchangé :

```text
C = p ∧ ¬q ∧ r
V = {p, q}
A = ¬p ∧ q
```

Pour `q := r` avec `r` inchangé :

```text
C = true
V = {q}
A = (q ↔ r)
```

Pour `q := ¬q`, le triplet simple ne suffit pas, car `A` devrait lire l'ancienne valeur de `q`. Deux choix : **découper en cas disjoints** (`q=0 → q=1`, `q=1 → q=0`) ou employer une **relation locale** sur une copie temporaire de `q`.

### Cas des réseaux P/T 1-bornés

Une transition ordinaire P/T se déclenche lorsque chaque place d'entrée contient au moins le nombre de jetons exigé. Le marquage après tir est :

\[
M'(p)=M(p)-Pre(p,t)+Post(p,t).
\]

Dans un modèle effectivement **1-borné sur tous ses états atteignables** :

- entrée seulement : bit fixé à 0 après tir ;
- sortie seulement : bit fixé à 1 après tir ;
- entrée et sortie de même poids : bit inchangé, mais précondition de présence à vérifier ;
- place non concernée : bit inchangé.

**Attention :** dans un réseau P/T ordinaire, une place de sortie déjà occupée n'interdit pas *par définition* le tir. Si la 1-bornitude est prouvée sur les états atteignables, ce cas ne doit pas survenir sur un tir effectivement atteignable ; sinon il faut rejeter l'encodage 1-bit, traiter la capacité explicitement ou adopter un encodage k-borné. Ajouter systématiquement `¬output` aux gardes **change la sémantique** hors de ce domaine.

## 3. Représentation intermédiaire (IR)

L'IR doit être commune à toutes les stratégies et indépendante de la syntaxe PNML.

```ocaml
type var_set = Var_set.t

type simple_update = {
  guard      : Bdd.t;      (* garde sur l'état ancien *)
  overwritten: var_set;    (* anciennes valeurs effacées *)
  assigned   : Bdd.t;      (* contraintes sur les valeurs nouvelles *)
}

type local_update =
  | Simple of simple_update
  | Cases of simple_update array
  | Local_relation of {
      read_vars : var_set;
      written   : var_set;
      fresh     : var_set;
      relation  : Bdd.t;  (* ancienne valeur ↔ valeurs temporaires *)
    }

type event = {
  id          : int;
  name        : string;
  update      : local_update;
  read_support: var_set;   (* ensemble des bits inspectés *)
  write_set   : var_set;   (* ensemble des bits modifiés *)
  top_level   : int option;
  bottom_level: int option;
  group       : int;
}
```

**Contrats de compilation :**

- `read_support` contient toutes les variables lues par l'activation **et par le calcul de l'affectation** ; `write_set` contient les variables effectivement modifiées.
- `Simple` est choisi uniquement lorsque l'écrasement des anciennes valeurs est correct.
- `Cases` constitue une union de sous-transitions exactes ; pour un événement déterministe, leurs gardes peuvent être construites disjointes.
- `Local_relation` est le repli général ; seules les variables de sortie effectivement modifiées ont besoin de copies temporaires.
- Le prétraitement doit enregistrer les événements inconditionnels, identités et impossibles.
- Les niveaux doivent être recalculés après tout éventuel changement global de l'ordre des variables.

### Interface commune

```ocaml
val post_event : Bdd.t -> event -> Bdd.t
val post_all   : Bdd.t -> event array -> Bdd.t
val pre_event  : Bdd.t -> event -> Bdd.t

val reachable  :
  strategy:strategy ->
  initial:Bdd.t ->
  events:event array ->
  Bdd.t
```

Implémentation de base du cas simple :

```ocaml
let post_simple p u =
  let remainder =
    Bdd.and_exists p u.guard u.overwritten
  in
  Bdd.and_ remainder u.assigned
```

### Préimage sans transition globale

Pour la même transformation simple, la préimage d'un ensemble cible `Q` est :

\[
\boxed{\operatorname{Pre}_t(Q)=C_t\land\exists_{V_t}(Q\land A_t)}.
\]

Les variables de `V_t` dans le terme `Q ∧ A_t` sont interprétées comme **nouvelles** valeurs ; une fois quantifiées, les anciennes valeurs sont réintroduites exclusivement par `C_t`. Les variables hors de `V_t` restent inchangées.

Vérifier expérimentalement, pour tout couple d'états `s`, `s'` des petits modèles, que :

\[
s'\in Post_t(\{s\})\quad\Longleftrightarrow\quad s\in Pre_t(\{s'\}).
\]

Cela ouvre la voie aux recherches de contre-exemples, aux propriétés de sécurité et aux parcours rétrogrades.

### Transitions k-bornées

Pour les places contenant plusieurs jetons, mettre à jour un compteur binaire de `b` bits par addition/soustraction :

- *Cas énumérés* : décomposer les anciennes valeurs utiles en classes, puis utiliser des `Simple` ; envisageable si les valeurs locales sont peu nombreuses.
- *Relation locale* : introduire uniquement `b` bits de sortie temporaires pour le compteur concerné, calculer la conjonction avec le garde et la relation, quantifier les anciens bits, puis **renommer les temporaires vers les bits libérés**. Les autres variables restent intactes.
- Vérifier sous-débordements et sur-débordements : dans un P/T ordinaire ils n'ont pas la même signification que dans un réseau à capacité explicite.

Ce mode est optionnel pour la première étape, mais il faut prévoir le cas `unsupported` plutôt que produire un résultat incorrect.

## 4. Stratégie A — BFS symbolique par fronts (référence)

Soit `I` l'ensemble initial. La version par fronts calcule exactement les états atteignables et fournit les distances minimales en nombre de tirs si les fronts sont conservés.

```ocaml
let bfs_frontier ~initial ~events =
  let reach = ref initial in
  let frontier = ref initial in
  while not (Bdd.is_false !frontier) do
    let succ = post_all !frontier events in
    let fresh = Bdd.diff succ !reach in
    reach := Bdd.or_ !reach fresh;
    frontier := fresh
  done;
  !reach
```

**Invariants :** `frontier ⊆ reach` ; chaque nouveau front est disjoint des précédents ; chaque état atteint possède un chemin depuis `I`. À terminaison : `Post(reach) ⊆ reach`, et c'est le plus petit ensemble clos contenant `I`.

Avantages : algorithme simple, test de référence, nombre d'itérations interprétable, comptages par distance si nécessaires.

Risques : les grands fronts, le `Or` global et les nombreux parcours de tous les événements. Pour les réseaux très asynchrones, le nombre de tours peut être élevé.

### Raccourcis pour les boucles de transitions

Sur les réseaux réduits traités par BFS avec C68MT, le moteur recherche des séquences
courtes qui rétablissent le marquage des places certifiées 1-bornées et déplacent des
jetons dans les compteurs. Pour chaque séquence retenue, il compose les relations
avec leurs gardes et calcule les puissances de deux par `AndExists` sur les bits
intermédiaires. Les bits écrits par au moins une transition de la boucle occupent
trois positions. Les autres occupent une seule position, partagée entre les
relations et accessible aux gardes. Une boucle qui écrit `k` des `n` bits
d’état utilise ainsi `n + 2k` variables, dans la limite de 65 536 de C68MT.

Le moteur conserve les puissances d’au plus 100 000 nœuds. Chaque opération
facultative utilise aussi un budget natif d’expansions pendant le calcul. Le BFS essaie
les puissances les plus longues en premier sur des fronts de taille bornée et ajoute
les états atteints à l’exploration. Les transitions originales servent aux images
ordinaires, aux propriétés de transition et à la reconstruction des témoins.

Le rapport expose les séquences et leurs puissances maximales dans `loop_shortcuts`,
avec le nombre de variables de chaque boucle. `loop_shortcut_variables` donne le
maximum et `loop_shortcut_images` le nombre d’images tentées.

## 5. Stratégie B — Point fixe global (full-set)

```ocaml
let global_fixpoint ~initial ~events =
  let reach = ref initial in
  let changed = ref true in
  while !changed do
    let next = Bdd.or_ !reach (post_all !reach events) in
    changed := not (Bdd.equal next !reach);
    reach := next
  done;
  !reach
```

Cette variante retravaille les états anciens à chaque passe. **Elle est généralement moins intéressante que le BFS-frontier**, mais sert de baseline de validation et peut bénéficier de partages ou de caches différents selon les modèles.

Ne jamais utiliser la cardinalité seule pour tester le point fixe : utiliser l'égalité canonique des ensembles (ou une équivalence formelle si les représentations diffèrent).

## 6. Stratégie C — Chaining / Gauss–Seidel symbolique

On applique les événements **les uns après les autres** au `reach` déjà enrichi, puis on recommence jusqu'à fermeture complète.

```ocaml
let chaining ~initial ~events =
  let reach = ref initial in
  let changed = ref true in
  while !changed do
    changed := false;
    Array.iter (fun t ->
      let fresh = Bdd.diff (post_event !reach t) !reach in
      if not (Bdd.is_false fresh) then begin
        reach := Bdd.or_ !reach fresh;
        changed := true
      end
    ) events
  done;
  !reach
```

**Différence avec BFS :** un nouvel état généré par l'événement `t1` peut être consommé par `t2` **dans la même passe**. L'ordre des événements influence donc les temps et les intermédiaires, mais pas le point fixe final.

Variantes à mesurer : ordre PNML, ordre inverse, tri des événements par `top_level`, par largeur de support, puis réordonnancement adaptatif. Ne pas interpréter les passes comme distances minimales.

## 7. Stratégie D — Worklist de deltas (éviter de retraiter l'ancien)

Chaque lot `delta` contient des états nouvellement atteints. On applique tous les événements à ce lot, puis on empile les nouveaux résultats.

```ocaml
let delta_worklist ~initial ~events =
  let reach = ref initial in
  let pending = Queue.create () in
  Queue.push initial pending;
  while not (Queue.is_empty pending) do
    let delta = Queue.pop pending in
    Array.iter (fun t ->
      let candidates = post_event delta t in
      let fresh = Bdd.diff candidates !reach in
      if not (Bdd.is_false fresh) then begin
        reach := Bdd.or_ !reach fresh;
        Queue.push fresh pending
      end
    ) events
  done;
  !reach
```

**Correction :** chaque nouvel état sera finalement traité par **tous** les événements ; la file doit être équitable et les lots ne doivent pas être abandonnés. L'ordre des retraits peut modifier fortement le nombre de petits ROBDD intermédiaires.

**Attention aux optimisations par dépendance :** ce n'est **pas** toujours correct de ne réveiller que les événements dont les variables lues intersectent les variables écrites par l'événement précédent. Un état nouveau peut rendre utiles des transitions indépendantes, du fait de ses autres coordonnées conservées. Toute réduction des réveils doit s'appuyer sur une preuve de commutation/fermeture ou un algorithme de saturation correctement défini.

Règles pratiques : fusionner de petits lots, limiter la profondeur et le nombre de lots en attente, et libérer les références racines dès qu'elles sont inutiles.

## 8. Stratégie E — Partitionnement et regroupement d'événements

Au lieu de `Post_all` monolithique, utiliser des groupes `G1 ... Gk` :

\[
Post(P)=\bigvee_{g=1}^k\ \bigvee_{t\in G_g}Post_t(P).
\]

**Cette égalité est exacte**, quel que soit le regroupement. Un groupe peut être évalué séquentiellement ou en parallèle.

### Critères de regroupement

- variables lues/écrites proches dans l'ordre ROBDD ;
- ensemble `write_set` de petite taille ;
- événements partageant des préconditions ;
- transitions d'un même composant ou d'une même unité NUPN ;
- limiter la taille des ROBDD intermédiaires `Or`.

Deux modes distincts :

1. **Partitionnement disjonctif** : appliquer chaque groupe au même `P`, puis réunir les sorties ; les groupes sont parallélisables.
2. **Fermeture locale par groupe** : calculer le point fixe d'un groupe sur `reach`, passer au groupe suivant, recommencer les groupes jusqu'à stabilisation globale ; c'est du *chaining hiérarchique*, **pas encore** la saturation de Ciardo.

Optimisation de réunion : arbre équilibré d'unions, ordre par taille estimée des ROBDD ou fusion en flux ; mesurer le coût des `Or` et les pics de nœuds. Une relation contenant 150 nœuds peut malgré tout produire un grand intermédiaire en `AndExists`.

## 9. Stratégie F — Saturation par blocs (prototype accessible)

Découper les variables en blocs `B0 ... Bm`, et affecter les événements à des groupes d'après leur support. Exemple d'une heuristique : niveaux des variables lues et écrites, amplitude entre niveau minimal et maximal, fréquence des dépendances.

```text
reach := initial
repeat
    changed := false
    for each block/group in chosen order:
        repeat
            new := union(Post_t(reach), for t in group) \ reach
            reach := reach ∪ new
        until new = empty
        if group added states then changed := true
until not changed
```

**Correction :** toutes les transitions doivent être considérées au cours des passes globales, et les fermetures locales doivent être monotones. Cela calcule bien le même ensemble atteignable qu'un point fixe global dans un système fini.

**Limitation :** les transitions traversant plusieurs blocs obligent à répéter les passes ; une fermeture locale sur le ROBDD complet n'exploite pas encore toutes les propriétés d'une vraie saturation récursive. Le nom recommandé dans la CLI est `block-closure`, et non `saturation`, pour éviter toute confusion expérimentale.

## 10. Stratégie G — Saturation récursive (objectif de recherche)

La **saturation** introduite par Ciardo, Lüttgen et Siminiceanu fonctionne historiquement avec des MDD et des événements locaux. Elle calcule des **points fixes locaux, du bas vers le haut**, directement sur les sous-diagrammes, en exploitant les niveaux auxquels chaque événement agit. Ses économies proviennent principalement de l'évitement de grands fronts globaux.

Pour `c68` :

1. Associer à chaque événement son niveau supérieur pertinent (`top_level`) et sa décomposition par niveaux.
2. Définir une application locale d'événement sur un sous-graphe de ROBDD, et pas seulement `post_event` sur une racine globale.
3. Saturer récursivement les sous-graphes inférieurs avant les nœuds supérieurs.
4. Lorsqu'un événement crée de nouvelles branches, saturer ces nouvelles branches avant de remonter.
5. Mémoïser les fermetures locales et les applications d'événements par `(event_id, ref, contexte)` ; tenir compte des arêtes complémentées, de la profondeur et des identifiants recyclés par le GC.
6. Gérer explicitement les dépendances inter-niveaux pour garantir que tous les événements nécessaires sont finalement déclenchés.
7. Prévoir des barrières GC et une politique de cache compatibles avec le traitement concurrent de sous-graphes.

**Ne pas prétendre que `post_event` + boucle sur les événements constitue à lui seul une implémentation de la saturation.** Une nouvelle récursion sur les sous-graphes et une représentation exploitable des événements par niveau seront nécessaires.

**Particularité `c68` :** les six dernières variables sont stockées dans des tables terminales `uint64_t`. Les opérateurs locaux doivent traiter correctement les niveaux absorbés par ces feuilles : application de masques, cofactors et quantification sur les 64 valuations locales. La saturation doit rester définie indépendamment du fait qu'un niveau soit explicite ou intégré à une feuille.

### Références

- Ciardo, Lüttgen, Siminiceanu (2001), *Saturation: An Efficient Iteration Strategy for Symbolic State-Space Generation* : <https://ntrs.nasa.gov/citations/20010022506>.
- Ciardo, Marmorstein, Siminiceanu (2006), *The Saturation Algorithm for Symbolic State-Space Exploration*, STTT, DOI <https://doi.org/10.1007/s10009-005-0188-7>.
- Ciardo, Lüttgen, Miner (2007), *Exploiting Interleaving Semantics in Symbolic State-Space Generation* : <https://eprints.whiterose.ac.uk/id/eprint/6158/>.

## 11. Heuristiques d'ordre des variables

Il n'y a **plus de raison générale d'entrelacer `S` et `S'`** pour les transformations `Simple` qui opèrent en place. Il faut optimiser les ensembles d'états, les gardes et la localité des événements.

Construire un hypergraphe :

- un sommet par variable ;
- une hyperarête par transition portant sur `read_support ∪ write_set` ;
- poids éventuel : fréquence, taille intermédiaire estimée, nombre de réapplications.

Tester au moins :

1. Ordre PNML (baseline).
2. Par unités NUPN / composantes connexes.
3. BFS sur le graphe de dépendances depuis les variables les plus connectées.
4. Clustering par blocs, puis optimisation locale des échanges de variables.
5. Ordre qui minimise les intervalles des supports :

   \[
   span(t)=\max\{level(x):x\in support(t)\}-\min\{level(x):x\in support(t)\}.
   \]

`span(t)` est une **heuristique**, pas un prédicteur fiable du nombre de nœuds ou du temps d'exécution. Mesurer aussi les coupures entre blocs, la taille des ROBDD de garde, les nœuds créés et les temps d'application.

### Feuilles terminales de 64 bits

Comparer les ordres qui placent dans les **six dernières variables** :

- un bloc local complet ;
- les bits d'un compteur ;
- un groupe de places mutuellement exclusives ;
- six variables d'événements très actifs.

Le gain éventuel sur les ensembles d'états doit être mis en balance avec la complexité des mises à jour locales. Il n'est pas nécessaire que les six variables soient consécutives dans le PNML : seule compte leur position dans l'ordre du ROBDD.

## 12. Sélection automatique de stratégie

Le mode `auto` choisit un algorithme initial à partir de propriétés mesurables, puis peut essayer plusieurs profils sur un **échantillon contrôlé**, avant le calcul final.

### Profil structurel à calculer

```ocaml
type model_profile = {
  variable_count       : int;
  event_count          : int;
  mean_read_support    : float;
  mean_write_support   : float;
  mean_event_span      : float;
  component_count      : int;
  model_is_proven_safe : bool;
  encoded_counter_bits : int;
  strong_locality      : bool;
}
```

### Politique initiale (heuristique, non garantie)

| Structure observée | Stratégie initiale | Alternative à comparer |
|---|---|---|
| Petit modèle, validation | `bfs-frontier` | `global-fixpoint` |
| Peu de transitions, faible diamètre supposé | `bfs-frontier` | `chaining` |
| Beaucoup de transitions locales | `chaining` | `delta-worklist` |
| Groupes relativement indépendants | `block-closure` | `chaining` |
| Beaucoup de niveaux, forte localité par blocs | `block-closure` | saturation récursive lorsqu'elle existe |
| Transitions complexes / compteurs | `bfs-frontier` avec `Local_relation` | `chaining` |

**Pilotage court** : ne pas extrapoler simplement le nombre d'états du premier pli ; essayer plusieurs stratégies sur des modèles modestes, ou sur une limite commune de temps/nœuds, mesurer le débit de découverte et le pic mémoire, puis redémarrer proprement. Le nombre de découvertes n'est pas à lui seul un bon indicateur : un gros ensemble atteignable peut avoir un ROBDD compact.

Éviter d'annoncer un choix « optimal ». En cas de pression mémoire, privilégier les stratégies à plus petits intermédiaires ; si une exploration prend trop longtemps, conserver des points de mesure pour diagnostiquer le goulet réel.

## 13. Parallélisme et mémoire

Le moteur `c68mt` dispose d'une table unique et de caches partagés. Les stratégies d'exploration doivent **ne pas dupliquer les gestionnaires ROBDD** par worker.

- BFS : calculer les `Post_t(frontier)` en parallèle, puis agréger les résultats par groupe.
- Chaining : les étapes modifient immédiatement `reach` ; un naïf parallélisme entre événements perd l'effet Gauss–Seidel. Paralléliser **à l'intérieur** des images ou par phases dont l'agrégation reste déterministe.
- Worklist : lots de delta distribuables, mais mise à jour atomique/logiquement sérialisée de `reach` pour éviter les pertes de nouveaux états ; les références racines doivent être protégées pendant le GC.
- Saturation récursive : privilégier de grosses tâches ; la dépendance parent/enfant et le mémo de fermeture rendent l'ordonnancement délicat.
- Eviter une tâche par nœud : seuils, futures avec attente coopérative et limite globale de tâches en vol.
- Les caches `AndExists` doivent distinguer les ensembles de variables quantifiées ; si le `var_set` diffère entre événements, l'identité de ce jeu de variables fait partie de la clé.
- Les opérations de comptage n'appartiennent pas au chemin critique du calcul.

### Budget de mémoire MCC

Prévoir des plafonds explicites pour l'ensemble du processus, pas seulement les caches :

```text
budget_total          = configuré (ex. < 16 Gio pour MCC)
budget_nodes          = dynamique
budget_cache_and      = dynamique et évictable
budget_cache_andexists= dynamique et évictable
budget_work_queues    = plafonné
budget_gc_reserve     = réserve non allouable aux caches
```

Éviter le swap et prévoir un repli lorsque les caches doivent être évincés. Une entrée de cache supprimée ne doit jamais invalider la correction ; le GC ne doit pas recycler un identifiant encore référencé par une entrée non purgée.

## 14. Propriétés MCC calculables

À partir de l'ensemble exact `R = Reachable(I)` :

- **Cardinalité** `|R|` : comptage des affectations valides dans le domaine d'état, avec gestion des variables sautées et des feuilles `uint64_t`.
- **Deadlocks** : `Dead = R ∧ ¬(∨ Enabled_t)` ; un état n'est bloqué que si **aucun** événement sémantiquement activable n'existe.
- **Reachability** d'une propriété `Q` : `R ∧ Q ≠ false` ; fournir un témoin si satisfiable.
- **Sûreté globale** `AG φ` (dans une interprétation simple du système de transitions) : `R ⊆ φ`.
- **Témoins et traces** : enregistrer des couches BFS ou utiliser `Pre_t` pour reconstruire une trace ; un état isolé ne suffit pas à prouver son atteignabilité aux yeux d'un vérificateur externe.

Les propriétés temporelles plus générales (CTL/LTL, fairness, stutter, deadlocks et conventions de chemins finis) demandent des algorithmes distincts. **Ne pas déduire que la génération de l'espace d'états suffit à supporter toutes les catégories MCC.**

## 15. Instrumentation et protocole de benchmark

Mesurer par **stratégie / modèle / configuration**, sans multiplier les `count` complets à chaque itération.

```text
model, model_sha256, strategy, var_order, encoding, workers
elapsed_wall_s, cpu_time_s, peak_rss_bytes
reached_count_exact_or_unknown, result_status, final_reach_nodes
rounds_or_events_fired, frontier_peak_nodes, intermediates_peak_nodes
and_calls, andexists_calls, or_calls, cache_hits, cache_misses
cache_evictions, nodes_created, nodes_live_peak, gc_count, gc_time_s
count_time_s, count_nodes_time_s, diagnostics_enabled
```

**À distinguer** : nombre d'événements effectivement déclenchés dans des états concrets (potentiellement astronomique) et nombre d'**applications symboliques** `Post_t` réalisées par l'outil.

Exécutions comparables : même modèle, même sémantique, même ordre de variables ou comparaison explicitement isolée, même budget, mêmes workers, diagnostics désactivés pour les mesures de vitesse. Répéter les tests et conserver médiane + dispersion. Un `count_nodes` sur des BDD de millions de nœuds peut à lui seul modifier le classement des stratégies.

## 16. Validation fonctionnelle

### Tests unitaires

1. Place consommée, produite, lue, inchangée ; absence de transition ; transition identité.
2. Gardes fausses/vraies ; événements concurrents ; événements commutatifs et non commutatifs.
3. `Simple`, `Cases`, `Local_relation` : equivalence avec une transition explicite indépendante sur des micro-modèles.
4. Comparaison entre `Post_t` et `Pre_t`, dans les deux directions.
5. Cas limites des feuilles 64 bits : 0, 1, 5, 6, 7, 8, 255, 256, 257 variables ; bits quantifiés parmi les six derniers.
6. Références complémentées et variables absentes d'un sous-graphe.
7. Exécution `1`, `2`, `4` workers ; arrêt GC pendant les jobs ; limites mémoire.
8. Réseaux non 1-bornés : rejet ou encodage plus large, jamais troncature silencieuse.

### Test différentiel obligatoire

Pour chaque petit modèle, calculer indépendamment l'ensemble des états atteignables par un explorateur explicite (`Set` de marquages). Comparer :

```text
explicit == bfs-frontier == global-fixpoint
         == chaining == delta-worklist == block-closure
         == saturation (quand disponible)
```

En cas de différence, calculer une différence symétrique des ensembles et extraire un marquage témoin ; vérifier à quel moment son statut diverge. Pour la saturation, tester aussi des modèles à événements traversant plusieurs blocs et des cycles de réactivation.

### Certificat minimal d'un ensemble atteignable

Un ensemble `R` déclarant la fermeture doit vérifier :

\[
I\subseteq R,\qquad Post(R)\subseteq R.
\]

**Cela ne suffit pas** à prouver que `R` est le *plus petit* ensemble atteignable : un sur-ensemble clos satisfait aussi ces deux propriétés. La construction inductive à partir de `I`, une trace justificative, ou un certificat additionnel est nécessaire pour certifier l'exactitude globale de `R`.

## 17. Commandes CLI proposées

```bash
# Référence correcte et facile à comparer
mcc-c68 solve model.pnml --strategy bfs-frontier \
  --transition-repr local --workers 1 --mem-budget 14GiB

# Événements locaux, effets immédiats
mcc-c68 solve model.pnml --strategy chaining \
  --event-order span --workers 4 --mem-budget 14GiB

# Travail sur les deltas
mcc-c68 solve model.pnml --strategy delta-worklist \
  --batch-max-nodes 200000 --workers 4

# Prototype de fermeture par blocs, pas saturation récursive
mcc-c68 solve model.pnml --strategy block-closure \
  --groups auto --var-order dependency

# Sélection empirique avec diagnostics détaillés
mcc-c68 solve model.pnml --strategy auto \
  --profile-json out.json --count-policy end

# Validation de plusieurs moteurs sur de petites instances
mcc-c68 validate model.pnml \
  --against explicit --strategies bfs-frontier,chaining,delta-worklist,block-closure
```

Les options ci-dessus sont une **interface proposée**, pas des commandes déjà implémentées.

## 18. Plan d'implémentation et critères d'acceptation

| Étape | Livrable | Critère mesurable |
|---|---|---|
| M0 | IR d'événements + `post_simple` + `pre_simple` | Tests exhaustifs sur petits jeux de bits |
| M1 | `bfs-frontier`, `global-fixpoint` | Résultat identique à explorateur explicite |
| M2 | `chaining`, ordre événementiel configurable | Même fermeture ; mesures par opération |
| M3 | `delta-worklist`, fusion de lots | Même fermeture ; file bornée |
| M4 | Groupes d'événements + `block-closure` | Même fermeture sur modèles cycliques |
| M5 | Encodage local des compteurs k-bornés | Accord avec sémantique P/T, pas de troncature |
| M6 | Ordre des variables depuis hypergraphe + mode `auto` | Benchmarks reproduisibles |
| M7 | Saturation récursive | Correction croisée, puis comparaison de pics mémoire |
| M8 | Résultats MCC et certificats de traces | Sorties compatibles, sous budget mémoire |

**Ordre conseillé :** M0–M4 avant d'intervenir sur la récursion ROBDD. M5 dépend de la sélection effective des modèles PNML ; si les premiers modèles sont 1-bornés, M5 peut être différé. M7 ne doit être abordé qu'après l'établissement d'une baseline solide sur des modèles asynchrones avec événements locaux.

## 19. Points à documenter dans le dépôt

- **Sémantique exacte de PNML** : P/T, bornitude, arcs non pris en charge et conventions d'activabilité.
- **Preuves de correction des mises à jour locales** et limites des `Simple`.
- **Raisons du choix automatique de stratégie** ; jamais déduites seulement du nombre de variables.
- **Contrat mémoire de `c68mt`** et coordination du GC.
- **Limites de la saturation expérimentale** : ne pas rebaptiser le chaining en saturation.
- **Séparation des frais de diagnostics et de calcul** dans tous les benchmarks.

---

### Bibliographie de départ

1. Ciardo, Lüttgen, Siminiceanu, *Saturation: An Efficient Iteration Strategy for Symbolic State-Space Generation*, TACAS 2001. <https://ntrs.nasa.gov/citations/20010022506>.
2. Ciardo, Marmorstein, Siminiceanu, *The Saturation Algorithm for Symbolic State-Space Exploration*, STTT 8, 2006. <https://doi.org/10.1007/s10009-005-0188-7>.
3. Ciardo, Lüttgen, Miner, *Exploiting Interleaving Semantics in Symbolic State-Space Generation*, Formal Methods in System Design, 2007. <https://eprints.whiterose.ac.uk/id/eprint/6158/>.
4. Model Checking Contest, modèles et résultats : <https://mcc.lip6.fr/>.

**Remarque :** ce document décrit l'architecture de calcul symbolique et les expériences, pas une soumission MCC complète. L'acquisition et l'analyse PNML, le protocole officiel d'exécution et le packaging relèvent du document de plan général `mcc_c68_plan.md`.
