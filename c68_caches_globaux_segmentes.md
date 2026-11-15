# C68 — Caches globaux segmentés et exécution multithread

**Statut :** proposition d'architecture et de protocole d'implémentation  
**Portée :** ROBDD à table unique, arêtes complémentées, feuilles terminales éventuellement représentées par des tables de vérité sur 64 bits, opérations `make`, `And`, `AndExists`.  
**Objectif :** permettre à plusieurs travailleurs d'opérer sur **un seul graphe ROBDD canonique**, sans dupliquer les nœuds ni les gros caches de calcul, tout en respectant un **budget mémoire global strict**.

## 1. Décisions architecturales

| Élément | Décision | Durée de vie / politique |
|---|---|---|
| Nœuds ROBDD | **Un seul graphe partagé** | Nœuds immuables après publication ; récupération uniquement sûre pour tous les threads |
| `make` | **Table unique globale, segmentée** | Aucun nœud vivant évincé ; canonicalité garantie |
| Cache `And` | **Global, segmenté** | Entrées facultatives ; générations `new` / `old` récupérables |
| Cache `AndExists` | **Global, segmenté** | Même principe, clés associées à l'ensemble exact des variables quantifiées |
| Allocation | Pools/slabs de nœuds partagés, éventuellement avec réserves locales bornées | Identifiants de nœuds stables pendant leur vie |
| GC | **Stop-the-world** dans une première version | Arrêt de tous les travailleurs aux points sûrs |
| Ressources temporaires | Piles et racines privées à chaque travailleur | Enregistrées auprès du GC global |
| Mémoire | Un **budget global** sur toutes les allocations pertinentes | Caches supprimables avant échec d'allocation |

**Distinction impérative :** la table de `make` n'est pas un cache sacrifiable. C'est la *table unique* : elle doit retrouver le nœud canonique `(variable, low, high)` tant que celui-ci est vivant. On ne peut pas purger ses entrées comme celles de `And` ou `AndExists`.

Deux caches de calcul distincts sont préférables au départ à une seule table mixte : ils partagent le même mécanisme de segmentation et le même budget, mais ne se concurrencent pas directement pour leurs entrées. Une fusion éventuelle pourra être testée ultérieurement.

## 2. Invariants non négociables

1. **Unicité :** pour tout triplet normalisé `(var, low, high)`, il existe au plus un nœud vivant dans la table unique ; deux créations concurrentes retournent le même identifiant.
2. **Réduction :** `low == high` renvoie directement `low`, sans insertion. Les normalisations propres aux arêtes complémentées et aux feuilles de vérité sont effectuées de manière déterministe.
3. **Immutabilité :** `var`, `low` et `high` ne sont jamais modifiés après publication.
4. **Sûreté des références :** aucun thread ne lit un nœud recyclé ; tous les résultats intermédiaires encore en usage sont protégés contre le GC.
5. **Validité de la mémoïsation :** une entrée `And` ou `AndExists` ne peut pas désigner un nœud mort ou un identifiant recyclé.
6. **Non-blocage récursif :** aucun verrou de segment n'est conservé pendant un appel récursif à `And`, `AndExists` ou pendant une opération susceptible de déclencher un GC.
7. **Budget :** toute capacité allouée est comptabilisée, y compris les tables temporaires utilisées lors des agrandissements.
8. **Progression :** le gestionnaire mémoire peut purger les caches de calcul sans détruire les ROBDD vivants.

## 3. Segmentation des trois tables

### 3.1 Organisation

Prévoir initialement **256 segments** par structure (paramétrable, puissance de deux) :

```text
                         Travailleurs 0 ... N-1
                              |      |      |
               +--------------+------+------+
               |              |             |
       unique_table[256]   and_cache[256]   and_exists_cache[256]
       (nœuds durables)    (new + old)      (new + old)
               |              |             |
               +--------------+-------------+
                              |
                     Gestionnaire mémoire
                     + allocateur + GC
```

Chaque segment possède sa **propre table de hachage** et son **propre verrou**. Une seule table avec 256 mutex n'est pas suffisante si le sondage (`probing`) peut traverser les frontières des segments.

**Hachage :** `shard = hash(key) & (SHARD_COUNT - 1)` ; le reste des bits du hachage sert au placement dans le segment. Les recherches et insertions portant sur la même clé doivent toujours cibler le même segment.

Les verrous peuvent être des `pthread_mutex_t` au départ. Des lectures optimistes/atomiques ne doivent être envisagées qu'après un profilage démontrant une contention réelle.

### 3.2 `make` : table unique partagée

```c
bdd make(var_t var, bdd low, bdd high) {
    normalize_complemented_edges_and_leaves(&var, &low, &high);
    if (low == high) return low;

    key k = {var, low, high};
    shard *s = &unique[hash(k) & (SHARD_COUNT - 1)];

retry:
    lock(s);
    bdd existing = lookup(s, k);
    if (existing != INVALID) {
        /* Garantir ici que le résultat reste vivant après déverrouillage. */
        protect_result(existing);
        unlock(s);
        return existing;
    }

    if (!has_reserved_node_slot_and_table_capacity(s)) {
        unlock(s);
        reserve_capacity_or_request_gc();  /* jamais sous le verrou */
        goto retry;                          /* double vérification obligatoire */
    }

    bdd node = insert_fully_initialized_node(s, k);
    protect_result(node);
    unlock(s);
    return node;
}
```

Ce code est **conceptuel** : `protect_result` doit être réalisé avec la stratégie de durée de vie des références de `c68` (références atomiques, racines temporaires ou autre protocole sûr). Il ne faut pas supposer que la seule présence dans la table unique rend un résultat vivant pour toujours.

Points importants :

- Calcul du hash, normalisation et cas trivials **avant** le verrou.
- Recherche et insertion **atomiques sur un même segment**.
- Après une réservation/extension effectuée hors verrou, **nouvelle recherche**, car un autre thread a pu insérer le nœud.
- Publication seulement après initialisation complète, avec synchronisation garantissant la visibilité mémoire.
- Une extension du stockage d'un segment ne doit pas invalider les références utilisées par d'autres threads.
- Si les nœuds sont identifiés par des indices dans des slabs, éviter les déplacements physiques ; si les pointeurs sont stables, leurs adresses doivent rester valides jusqu'au GC.

**Attention aux feuilles 64 bits :** toute canonicalisation des feuilles et des arêtes complémentées doit précéder la recherche ; les mêmes fonctions doivent produire la même clé dans tous les threads.

### 3.3 Cache global `And`

Clé logique : `(AND, min(a,b), max(a,b))`, après normalisations valides pour les arêtes complémentées. La commutativité permet de ne conserver qu'un ordre des arguments.

```text
And(a,b):
  cas triviaux
  consultation du cache segmenté (verrou bref)
  si hit : renvoi du résultat protégé
  si miss : déverrouillage ; calcul récursif
  construction du résultat via make()
  insertion éventuelle dans le cache (verrou bref)
  renvoi
```

Deux threads peuvent rater simultanément la même entrée puis calculer le même résultat : **c'est autorisé**. La table unique garantit que les nœuds produits seront canoniques. Il n'y a **aucun verrou conservé pendant la récursion**.

### 3.4 Cache global `AndExists`

Clé logique : `(AND_EXISTS, min(a,b), max(a,b), quantification_id)`.

`quantification_id` identifie **l'ensemble exact et immuable des variables quantifiées**. L'identifiant doit être interné et stable tant que des entrées le citent ; ne jamais réutiliser un identifiant pour un autre ensemble sans invalidation. Un simple `uint64_t mask` ne suffit pas si le nombre de variables BDD dépasse 64.

Il peut être utile d'inclure dans la clé l'état de la quantification restant à effectuer si la récursion utilise une représentation différente de l'ensemble global. Ce choix doit correspondre précisément à la sémantique de la fonction mémoïsée.

**Différence avec l'implémentation séquentielle :** un changement d'ensemble quantifié par un thread ne doit **pas** provoquer la purge globale, car d'autres threads peuvent simultanément utiliser d'autres ensembles. Les clés doivent isoler les contextes de quantification.

## 4. Caches générationnels segmentés

Chaque segment de `And` et `AndExists` contient deux générations :

```text
segment[i]
  mutex
  new : table de résultats récents
  old : table de résultats de la génération précédente
  statistiques (hits_new, hits_old, misses, rotations, évictions)
```

Lecture : chercher dans `new`, puis dans `old`. En cas de hit `old`, une promotion vers `new` peut être tentée. La rotation et la promotion se font sous le verrou du **seul segment concerné**.

À capacité atteinte :

1. Si le budget permet un agrandissement utile, le tenter.
2. Sinon, faire une rotation locale `old <- new`, `new <- table_vide`, en libérant l'ancien `old`.
3. Sous pression mémoire globale, libérer prioritairement les générations `old` de **tous les segments des deux caches**.
4. En dernier recours, vider/réduire les générations `new` elles-mêmes.

L'étape 2 doit utiliser une table vide préallouée ou une réservation garantissant qu'elle n'appelle pas le GC en tenant le verrou.

La politique de rotation ne doit jamais supprimer des nœuds ROBDD vivants : elle ne retire que des **entrées de mémoïsation**. Les références des résultats mémorisés restent toutefois soumises aux règles du §6.

Les générations ne sont **pas** synchronisées globalement : chaque segment tourne indépendamment, ce qui évite une pause générale à chaque remplissage.

## 5. Budget mémoire global

### 5.1 Limite par défaut

```text
memory_limit = configuration_explicitement_fixée
            ou 50 % de la RAM physique détectée
```

Sur une machine de 96 Gio : défaut ≈ **48 Gio**. Une limite explicite de 50 Gio reste possible. Sur Linux, prendre aussi en compte une limite cgroup ou une limite d'adresse mémoire si elles sont plus contraignantes.

Distinguer :

- **Mémoire indispensable :** nœuds vivants, table unique, métadonnées, racines, structures de calcul nécessaires.
- **Mémoire récupérable :** `And.new`, `And.old`, `AndExists.new`, `AndExists.old`, tables inutilisées, pools réellement restituables.
- **Mémoire temporaire :** réservations d'agrandissement, buffers et structures transitoires.

Le budget correspond à la **mémoire effectivement engagée/réservée par le moteur**, pas au simple nombre de nœuds logiques. Mesurer parallèlement le RSS réel, qui peut différer de la comptabilité interne en raison du runtime OCaml, de l'allocateur C et de la fragmentation.

### 5.2 Agrandissement des caches

La règle souhaitée est conservée, avec un budget partagé :

\[
\Delta M_{\mathrm{cache}} \leq \frac{M_{\max}-M_{\mathrm{engagé}}-M_{\mathrm{réserve}}}{8}
\]

- `M_engagé` inclut **les trois structures globales, tous leurs segments et toutes les allocations en cours**.
- `M_réserve` est une marge de sécurité, par exemple 10 % de `M_max` au départ.
- Le `1/8` s'applique au **solde global du moment**, pas à chaque thread ni simultanément à plusieurs demandes non comptabilisées.
- Réserver atomiquement les octets **avant** d'allouer ; annuler la réservation si l'opération échoue.
- Pour un redimensionnement, compter **l'ancienne et la nouvelle table simultanément**, jusqu'à restitution de l'ancienne.
- Les limites des caches sont une **capacité maximale**, pas un objectif de préallocation immédiate. La mémoire est prise progressivement au fur et à mesure des besoins.

Une politique facultative peut fixer un plafond agrégé à `And + AndExists` (par exemple 15 à 25 % du budget) pour éviter que les caches absorbent le budget nécessaire aux futurs nœuds ; ce pourcentage doit être mesuré, non imposé sans benchmark.

### 5.3 Récupération coordonnée sous pression

Au moment où `make`, un allocateur de nœuds, un pool ou un agrandissement réclame trop de mémoire :

1. **Ne détenir aucun verrou de segment.**
2. S'assurer que les allocations concurrentes tiennent compte du budget commun.
3. Purger progressivement les générations `old` de `And` **et** de `AndExists`.
4. Si nécessaire, réduire les générations `new` des deux caches.
5. Si nécessaire, demander un GC global des nœuds morts puis restituer les slabs libres lorsque c'est possible.
6. Réessayer l'allocation avec réservation atomique ; sinon remonter un échec contrôlé.

Ne pas dépendre uniquement de `malloc()` qui retourne `NULL` : **l'overcommit Linux** peut autoriser l'allocation puis tuer le processus au premier accès mémoire. Déclencher la récupération **avant** d'atteindre la limite.

En cas de besoin simultané, un seul coordinateur de récupération agit à la fois. Chaque segment n'est verrouillé que brièvement pour détacher sa génération ; la libération de grandes allocations peut s'effectuer après le déverrouillage, pourvu qu'aucun lecteur ne puisse encore y accéder.

## 6. GC, références et réutilisation des identifiants

C'est le point de correction le plus délicat.

### 6.1 Première version : GC stop-the-world

1. Une demande de GC devient visible pour tous les travailleurs.
2. Tous atteignent un **point sûr** en dehors des verrous des segments.
3. Chaque travailleur publie ses racines : paramètres et résultats temporaires encore utilisés dans ses récursions, y compris ceux non reliés aux racines OCaml.
4. Le système invalide/efface les caches de calcul concernés **avant de recycler** des identifiants qui pourraient figurer dans les clés ou les valeurs.
5. Le GC marque/collecte les nœuds morts, retire leurs entrées de la table unique, puis recycle les emplacements.
6. Tous reprennent.

Ce protocole évite qu'un cache renvoie un résultat dont l'identifiant correspond désormais à un autre nœud.

**Deux options sûres pour les caches :**

- **Simple au départ :** invalider intégralement `And` et `AndExists` lors de chaque GC qui recycle des nœuds.
- **Plus complexe :** conserver les caches si leurs entrées constituent des références fortes explicitement tracées par le GC, ou si un mécanisme prouvé de génération/validation empêche tout résultat périmé.

La première option coûte en réutilisation des calculs, mais simplifie nettement la correction. Une purge des seuls `old` n'est **pas suffisante** si des entrées `new` peuvent devenir périmées après recyclage.

### 6.2 Particularités importantes

- `make()` ne doit pas déclencher un GC pendant qu'il détient le verrou d'une table unique.
- Un nœud trouvé dans la table unique doit être protégé **avant** de permettre sa récupération concurrente.
- Un résultat trouvé dans un cache doit être protégé avant le déverrouillage ou conservé valide par un protocole explicite.
- Les racines C dans des appels récursifs sont aussi importantes que les racines OCaml.
- Les éventuels compteurs de références partagés doivent être atomiques ou manipulés uniquement sous une synchronisation garantissant leur sûreté.
- Les feuilles 64 bits et arêtes complémentées doivent être interprétées de manière identique pendant le GC et la normalisation.

## 7. Gestion des verrous et interblocages

**Règle générale :** garder les sections critiques très courtes.

Opération permise sous verrou de segment : recherche, vérification, publication d'un nœud préalloué, insertion cache, échange de pointeurs de générations.

Opération interdite sous verrou de segment : `And`/`AndExists` récursif, attente d'autres travailleurs, GC, acquisition bloquante de mémoire, redimensionnement susceptible de demander un GC, purge globale.

Le protocole de récupération doit empêcher les travailleurs de continuer à accéder à une génération détachée. On peut utiliser les mutex des segments pour publier le remplacement, puis libérer l'ancienne table après sa sortie de la portée des lecteurs.

Le coordinateur GC doit attendre que chaque travailleur ait quitté ses sections critiques ; aucun travailleur ne doit attendre le GC en gardant un verrou nécessaire à cette progression.

## 8. Numéro de thread, NUMA et ordonnanceur

Le gestionnaire ROBDD est **unique pour l'ensemble du processus**. Sur les deux Xeon E5-2665 (16 cœurs physiques, 32 threads logiques), démarrer avec 2, 4, puis 8 travailleurs sur un seul socket ; tester ensuite 16 travailleurs répartis sur les deux sockets. Ne pas présumer que 32 threads logiques sont plus rapides.

Les pools locaux sont autorisés **s'ils sont bornés et révocables** ; la table unique et les gros caches restent communs. Leurs pages mémoire pourront être réparties entre sockets (first-touch, interleave) selon les résultats de benchs NUMA. Des accès irréguliers distants peuvent limiter les gains.

Le pool de tâches de calcul est distinct des verrous de caches. Paralléliser seulement les branches ou partitions suffisamment volumineuses pour amortir les coûts d'ordonnancement. Ne jamais lancer une tâche par nœud ROBDD.

## 9. Instrumentation obligatoire

Collecter les compteurs **globalement et par segment**, avec agrégation légère :

| Composant | Compteurs |
|---|---|
| `make` | appels, simplifications, hits de table unique, insertions, temps d'attente des verrous, collisions, longueur de sondage |
| `And` | hits `new`, hits `old`, misses, promotions, rotations, évictions, taille en octets |
| `AndExists` | mêmes mesures ; nombre d'identifiants d'ensembles quantifiés et répartition des accès |
| Allocation | octets engagés, pic, réservations refusées, slabs libres, fragmentation estimée |
| Récupération | nombre de purges `old`/`new`, octets réellement récupérés, GC, pauses et temps total |
| Multithread | CPU consommé, temps réel, attente de verrous, travail dupliqué, répartition des tâches |
| OS | pic RSS, défauts de pages, bande passante/événements NUMA si disponibles |

**Attention aux compteurs en concurrence :** éviter un compteur atomique global incrémenté à chaque `make`. Utiliser des compteurs par travailleur ou par segment avec agrégation périodique pour ne pas introduire un nouveau point de contention.

## 10. Plan d'implémentation et de validation

### Étape 1 — Segmentation sans parallélisme

- Remplacer la table unique monolithique par des segments, tout en gardant **un seul thread**.
- Ajouter les deux caches globaux segmentés, en conservant le même comportement de recherche/rotation.
- Mesurer le coût de segmentation sur les benchmarks existants (`KQvK`, `KRvK`, `KBNvK`, Puissance 4 6×5).
- Vérifier que tous les comptes WDL, les couches et les résultats finaux restent identiques.

### Étape 2 — Sûreté multithread

- Sécuriser la publication des nœuds, les réservations mémoire et le cycle de vie des références.
- Ajouter les racines temporaires par travailleur et le protocole stop-the-world.
- Ajouter des tests où plusieurs threads appellent simultanément `make` sur **le même triplet**, puis sur des triplets différents.
- Tester des cycles de GC répétés pendant des opérations longues, afin de détecter les identifiants périmés et les usages après libération.
- Vérifier l'absence de fuite et de blocage avec les outils de vérification appropriés (sanitizers si compatibles, tests de stress).

### Étape 3 — Parallélisation limitée

- Exécuter `And` et `AndExists` en parallèle à granularité contrôlée, avec une table unique et des caches réellement partagés.
- Benchmarks à 1, 2, 4, 8 et 16 travailleurs ; mesurer **temps réel, CPU cumulé et pic RSS**.
- Comparer également le nombre de hits interthreads, les attentes de verrous et le surcoût du GC.

### Étape 4 — Pression mémoire

- Tester des limites réduites (par exemple 1, 2, 4, 8 Gio sur des cas adaptés).
- Forcer des agrandissements concurrents et des purges coordonnées.
- Vérifier qu'aucune génération de cache périmée n'est consultée, qu'aucun nœud vivant n'est évincé de la table unique et que l'échec mémoire est contrôlé.
- Observer **RSS réel** et mémoire engagée après purges, pas seulement les compteurs de capacité des caches.

## 11. Critères d'acceptation

L'architecture est validée seulement si :

1. Les résultats sont strictement identiques entre 1 et N travailleurs.
2. Les créations concurrentes d'un même triplet retournent le même nœud canonique.
3. Aucun deadlock, accès après libération ou faux hit de cache n'apparaît en stress-test avec GC.
4. Le budget mémoire est respecté au niveau des allocations comptabilisées, avec un écart RSS mesuré et documenté.
5. Les gros caches `And` et `AndExists` ne sont pas dupliqués par travailleur.
6. Le gain multithread est positif sur un benchmark représentatif, sans explosion du pic mémoire.

## 12. Synthèse opérationnelle

**Architecture retenue :**

- **`make` :** table unique globale, 256 segments indépendants, verrou court par segment ; aucun nœud vivant évincé.
- **`And` :** cache global segmenté, deux générations par segment ; purge autorisée.
- **`AndExists` :** cache global segmenté, deux générations par segment ; identité de l'ensemble quantifié intégrée aux clés.
- **RAM :** limite globale configurable (50 % de la RAM par défaut), croissance des caches bornée par **1/8 du solde disponible sous budget**, réserve explicite et purges coordonnées.
- **GC :** stop-the-world initialement, protection de toutes les racines temporaires, invalidation sûre des caches lors du recyclage des nœuds.
- **Multithread :** aucune récursion sous verrou ; mesures sur 1/2/4/8/16 cœurs physiques avant toute optimisation lock-free.

**Principe directeur :** les nœuds canoniques sont globaux et persistants tant qu'ils sont vivants ; les résultats de calcul sont globaux mais sacrifiables. La synchronisation porte sur de petits segments, jamais sur une opération ROBDD récursive entière.
