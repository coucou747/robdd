# Implémentations C des ROBDD

Le répertoire est organisé par responsabilité et par backend :

| Répertoire | Responsabilité |
| --- | --- |
| `common/` | Contrat `robdd_backend`, identifiants ABI, opérations de tables 64 bits, repli multi-AND et compteur générique. |
| `ocaml/` | Racines OCaml, finalisation, verrou commun et points d’entrée FFI, regroupés par famille d’opérations. |
| `simple/`, `c64/`…`c67/` | Un adaptateur compilé et une implémentation historique privée par backend. |
| `c68/` | Représentation et références, mémoire, caches, opérations, comptage et transformations. C68-noalloc compile les mêmes morceaux avec `NOMALLOC`. |
| `c68mt/` | Racines natives, dispatch, transformations, parcours, comptage exact et statistiques. Le sous-répertoire `runtime/` contient le manager, le GC, l’internement, les caches, les contextes, l’ordonnanceur et sa configuration. |
| `vendor/` | Dépendances tierces inchangées (`khash.h`, avec sa licence). |

Chaque `backend_*.c` est une unité de compilation qui adapte son moteur à
`common/backend.h`. Les interfaces spécifiques sont déclarées dans
`c68/backend_68.h` et `c68mt/backend_68mt.h`, plutôt que redéclarées dans les
stubs. Les tables de callbacks utilisent des initialisateurs nommés ; les
identifiants numériques partagés avec OCaml sont explicités et restent stables.

Les fichiers `.inc` sont des implémentations privées, incluses dans un ordre
explicite par leur point d’entrée `.c`. Ils ne sont jamais compilés séparément :
les fonctions `static`, les références, les caches et les verrous appartiennent
à une seule unité de compilation. C68 et C68-noalloc conservent ainsi des
managers distincts ; C68MT conserve son manager partagé et ses invariants de GC.
Les différences de politique mémoire entre transformations C68 et C68MT sont
maintenues, même lorsque leurs parcours se ressemblent.

Les tests fonctionnels communs restent en OCaml. Leurs sondes natives sont dans
`test/c/` et les sources C des outils de mesure dans `bench/c/`. Les sondes
peuvent inclure un adaptateur ou un moteur privé pour vérifier hachage, caches,
comptage et concurrence. Le seul chemin d’inclusion nécessaire est
`-Ilib/robdd/c`, avec des inclusions qualifiées par backend.

Dune déclare les fragments transitifs comme dépendances ; il ne copie ni ne
renomme les moteurs en en-têtes générés. Les scripts de mesure suivent la même
organisation et leurs empreintes couvrent les `.c`, `.h` et `.inc`. Les
captures historiques conservent leurs anciens chemins et empreintes.
Le fichier `.clang-format` fixe le style local, sans réordonner les inclusions
ni reformater le code tiers.

C68 et C68-noalloc utilisent khash 0.2.8 pour leur ensemble unique, le cache
AND, les ensembles/mémos de transformation et le mémo de comptage local (voir
[KHash et licence](KHASH.md)). L'ensemble unique compare les nœuds par variable
et enfants normalisés et ne possède aucune référence. Un nœud est retiré avant
la libération de ses enfants. Les nœuds restent compacts (40 octets) ; leurs
identifiants 32 bits ne sont jamais réutilisés. L'épuisement des identifiants
remonte par le chemin d'erreur d'allocation.

Le cache AND est persistant, avec deux générations `new` et `old`. Une recherche
consulte `new`, puis `old` ; un hit dans `old` le promeut sans doublon. Chaque
entrée conserve une référence sur son résultat, sans retenir ses opérandes.
Les clés comparent explicitement type, identité et polarité des deux opérandes,
triés pour partager les appels commutatifs. Les adresses réutilisées par
NOMALLOC ne peuvent donc pas donner de faux hits.

Avant une insertion ou promotion dans un `new` plein, `old` est détruit et
`new` devient `old`. Les résultats détenus par un appelant ou une récursion
restent vivants. Les capacités sont adaptatives : à chaque croissance de table,
une génération vise au plus un huitième du budget encore disponible, arrondi
à une capacité khash inférieure. AND, AndExists et polarity_flip partagent ce budget.

`ROBDD_C68_MEMORY_LIMIT` fixe le plafond natif, par exemple `50Go`. Il accepte
un entier positif en octets, ou les suffixes `Ko`, `Mo`, `Go`, `To`, `Po`, `Eo`
(et `KB`…`EB`) en base 1000 ; `KiB`…`EiB` utilisent la base 1024. Les espaces,
signes, fractions, valeurs nulles et débordements sont rejetés au démarrage.
Sans réglage, le plafond vaut la moitié de la mémoire disponible du système,
limitée par la marge disponible des cgroups mémoire v1/v2 détectés sous
`/sys/fs/cgroup`, y compris les groupes parents. Chaque variante conserve son
propre budget et le configure une seule fois.

Le suivi comprend les nœuds, l'ensemble unique, les générations AND/AndExists/polarity_flip
et les réserves NOMALLOC, ainsi que les en-têtes de suivi alignés. Il inclut
les allocations de remplacement des tables pendant leur croissance. Les
allocations OCaml, les boîtes de racines, les buffers et mémos temporaires,
et les métadonnées internes de malloc sont hors budget : ce plafond ne borne
pas le RSS. NOMALLOC conserve ses réserves après libération logique des nœuds ;
les emplacements libérés sont réutilisables.

Lorsqu'une allocation suivie dépasse le budget ou échoue, les générations
`old` des **trois** caches sont détruites, puis l'allocation est retentée. Le
remplissage d'une réserve NOMALLOC réutilise d'abord les emplacements ainsi
libérés. Un échec persistant d'un cache laisse l'opération continuer sans
mémorisation ; un échec nécessaire à la création ou à l'internement d'un nœud
remonte comme erreur mémoire. Les racines encore détenues restent valides.

Les anciens réglages `ROBDD_C68_AND_CACHE_LIMIT` et
`ROBDD_C68_ANDEXISTS_CACHE_LIMIT` sont remplacés par ce plafond global et sont
désormais ignorés.

`C_stats.c68_cache_stats C68` (ou `C68_noalloc`) fournit les tailles, hits de
chaque génération, misses, promotions, rotations effectives et nœuds vivants.
`C_stats.c68_cache_clear` vide les deux générations sous le verrou commun et
préserve les racines OCaml. Les compteurs sont cumulatifs ; le vidage ne les
réinitialise pas. Le format du profil historique reste inchangé : les scopes
`and_create_caches`/`and_remove_caches` mesurent désormais les entrées/sorties
équilibrées des opérations, sans vidage. Les compteurs de chaînes/probes de
l'ancien cache restent à zéro avec khash. Les erreurs d'allocation des caches
optionnels désactivent seulement la mémorisation concernée ; celles de
l'ensemble unique font échouer l'opération sans publier de nœud non interné.

Les sondes natives sont exécutées depuis OCaml par `dune runtest`. Elles peuvent
aussi être contrôlées indépendamment avec ASan/UBSan :

```sh
cc -std=gnu11 -g -O1 -fsanitize=address,undefined -fno-omit-frame-pointer \
  -DC68_STANDALONE -Ilib/robdd/c test/c/c68_cache_probe.c -o /tmp/c68-asan
/tmp/c68-asan
# Même commande avec test/c/c68_noalloc_cache_probe.c pour NOMALLOC.
```

Le comptage public de C68/C68-noalloc utilise directement le parcours de
`c68/engine.inc`, avec son mémo khash local et le popcount des tables. Le callback
`count` du backend évite le parcours générique de `count.c` et ses boîtes
temporaires d'enfants. Le domaine explicite gère les indices non contigus,
les variables supplémentaires, les variables manquantes et l'arithmétique
modulaire des entiers OCaml. Les autres backends gardent `count.c`.
`count_nodes` compte les décisions physiques distinctes : parcours natif pour
C68MT, parcours avec cache des identifiants pour les autres moteurs. C68MT
propose aussi `count_exact_with_nodes`, qui fusionne ce diagnostic et le
comptage décimal exact. Voir les [détails C68MT](C68MT.md) et les
[mesures MCC](../../../data_mcc/README.md).

`and_exists vars a b` fusionne AND et quantification existentielle dans C68
et C68-noalloc. Les autres backends calculent successivement les deux
opérations. Le parcours C68 garde les variables non quantifiées avec `make`,
réunit les branches quantifiées par OR et projette les bits des tables par
opérations bit à bit. Les simplifications `true AND a` et `a AND a` conservent
la quantification à effectuer.

Le cache AndExists est indépendant du cache AND, mais partage son mécanisme
khash à deux générations et le budget mémoire global décrit ci-dessus.

`setcachevars_andexists` prépare un bitmap des indices 0 à 255, puis
`and_exists` exploite ce contexte sous le verrou natif. Le cache persiste
lorsque le bitmap est inchangé ; un changement libère ses deux générations.
Les indices au-delà de 255, qui ne peuvent apparaître dans un nœud C68, sont
sans effet. Les clés utilisent les mêmes identités non recyclées et polarités
que AND. Toute entrée possède une référence sur son résultat ; les opérandes
ne sont pas retenus. Une allocation manquée du cache continue sans mémorisation.

`C_stats.c68_and_exists_cache_stats` renvoie `{ cache; variable_set_changes }`,
où `cache` a le type des statistiques AND existantes. Les compteurs restent
cumulatifs. `c68_cache_clear` vide les trois caches sans invalider
les racines ni changer l'ensemble quantifié courant. Le profil ajoute
`and_exists` après les opérations existantes, dont les indices sont conservés.

`polarity_flip vars bdd` inverse simultanément les entrées correspondant à la
liste de variables : par exemple, `polarity_flip [x] (asserttrue x)` donne
`assertfalse x`. Les doublons comptent une seule fois et les variables absentes
sont sans effet. Toutes les variantes utilisent un parcours mémoïsé ; C68 et
C68-noalloc exécutent ce parcours en C, permutent directement les bits des
feuilles 64 bits et échangent les branches des nœuds sélectionnés. Un sous-graphe
situé sous toutes les variables sélectionnées est rendu directement.

Le cache natif de polarity_flip est persistant, à deux générations adaptatives,
et partage le budget global et le nettoyage sous pression des autres caches.
Son contexte est le bitmap des variables à inverser ; un changement vide ses
deux générations. L'ordre de la liste et les doublons ne changent pas ce contexte.
Les entrées utilisent les identifiants non recyclés des opérandes et conservent
une référence sur le résultat. Les racines complémentées partagent la même
entrée, puisque l'inversion des entrées commute avec la négation du résultat.
`C_stats.c68_cache_clear` vide aussi ce cache sans invalider les racines détenues.

C68MT adapte le code C68 en conservant ses valeurs compactes et ses
algorithmes natifs ; ses nœuds sont compactés à 32 octets. Il ajoute une table unique segmentée,
des caches globaux, un pool natif et un GC coopératif.
Voir [configuration, invariants et validation](C68MT.md).

## Validation de la réorganisation

Validation du 19 décembre 2026 sous le switch opam `default` :

```sh
opam exec -- dune build @all
opam exec -- dune runtest test -j 2
opam exec -- dune runtest test_mcc -j 1
```

Les trois commandes passent, dont les 16 tests des outils de mesure et les
42 tests Python MCC. Les sondes C68, C68-noalloc et C68MT (quatre workers)
passent également avec AddressSanitizer et UndefinedBehaviorSanitizer.

Les huit moteurs prétraités avec `-DNDEBUG` sont identiques à ceux d’avant
la réorganisation, à l’espacement près. Les 60 symboles natifs exportés sont
inchangés ; les dix unités de compilation passent la vérification des types
avec `-Werror=incompatible-pointer-types`. Le header tiers khash reste identique
octet pour octet. Le formatage des 71 sources, headers et fragments du projet
(hors code tiers) a été vérifié avec la configuration locale.
