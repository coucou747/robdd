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
