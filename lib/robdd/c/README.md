# Implémentations C des ROBDD

Chaque `backend_*.c` adapte une implémentation `robdd*.c` à l'interface commune
`backend.h`. Les implémentations historiques sont incluses directement dans leur
adaptateur : leurs fonctions et leurs variables sont privées (`static`), ce qui
permet de lier tous les backends sans renommer leurs symboles par des macros.

Les fichiers `robdd_64.c` à `robdd_68.c` conservent leur programme de démonstration
`main` lorsqu'ils sont compilés seuls. L'adaptateur et les sondes de test
activent `ROBDD_EMBEDDED` pour exclure ce programme lors de leur inclusion.
Les sondes incluent les mêmes sources pour tester certains détails internes.

`backend_68_noalloc.c` réutilise l'adaptateur C68 avec l'option `B68_NOALLOC`,
qui active la réserve de nœuds `NOMALLOC` de l'implémentation C68. Cette
variante possède ses propres données privées et son propre backend exporté.

Dune trouve les sources directement dans ce répertoire ; aucun fichier source
n'est copié ou renommé en en-tête généré.
