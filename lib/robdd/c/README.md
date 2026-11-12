# Implémentations C des ROBDD

Chaque `backend_*.c` adapte une implémentation `robdd*.c` à l'interface commune
`backend.h`. Les implémentations historiques sont incluses directement dans leur
adaptateur : leurs fonctions et leurs variables sont privées (`static`), ce qui
permet de lier tous les backends sans renommer leurs symboles par des macros.

Les tests des opérations communes sont écrits en OCaml et exécutés sur chaque
backend. Certaines sondes incluent aussi les sources C pour vérifier des détails
internes, comme le hachage et les caches.

`backend_68_noalloc.c` réutilise l'adaptateur C68 avec l'option `B68_NOALLOC`,
qui active la réserve de nœuds `NOMALLOC` de l'implémentation C68. Cette
variante possède ses propres données privées et son propre backend exporté.

Dune trouve les sources directement dans ce répertoire ; aucun fichier source
n'est copié ou renommé en en-tête généré.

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
restent vivants. Le seuil par génération vaut 500 000, configurable au démarrage
avec `ROBDD_C68_AND_CACHE_LIMIT` (entier décimal strictement positif ; espaces,
signes, débordements et valeurs hors capacité sont rejetés). Ce seuil borne les
entrées, pas les graphes retenus ni le RSS. NOMALLOC conserve ses réserves de
nœuds après leur libération logique.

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
  -DC68_STANDALONE -Ilib/robdd/c test/c68_cache_probe.c -o /tmp/c68-asan
/tmp/c68-asan
# Même commande avec test/c68_noalloc_cache_probe.c pour NOMALLOC.
```

Le comptage public de C68/C68-noalloc utilise directement le parcours de
`robdd_68.c`, avec son mémo khash local et le popcount des tables. Le callback
`count` du backend évite le parcours générique de `count.c` et ses boîtes
temporaires d'enfants. Le domaine explicite gère les indices non contigus,
les variables supplémentaires, les variables manquantes et l'arithmétique
modulaire des entiers OCaml. Les autres backends gardent `count.c`.
Le parcours OCaml `count_nodes` a été retiré de `C_adapter` et de l'interface
commune `Intf.S` ; il n'avait aucun appelant dans le dépôt.
