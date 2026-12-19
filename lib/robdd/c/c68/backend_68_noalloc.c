/* Variante C68 qui active NOMALLOC : les nœuds binaires libérés retournent
   dans une réserve réutilisable au lieu d'être alloués/libérés un par un. */
#define B68_NOALLOC
#include "c68/backend_68.c"
