/*
  Un robdd est une valeur étiquetée contenant une table de vérité uint64_t
  pour les variables 0 à 5 ou un pointeur vers un nœud binaire partagé.
  Les nœuds portent variable, identifiant, branches et compteur de références ;
  les indices décroissent vers les feuilles. Les références binaires ont un
  indicateur de négation, les tables sont inversées bit à bit. make normalise
  la branche false et partage les nœuds par hachage ; AND utilise des caches
  persistants à deux générations. NOMALLOC active une liste de nœuds réutilisables.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
#include <time.h>
#include <assert.h>
#include <string.h>
#include "vendor/khash.h"
#include <unistd.h>
#include <limits.h>
#include <errno.h>

#include "c68/memory.inc"
#include "c68/representation.inc"
#include "c68/cache.inc"
#include "c68/operations.inc"
#include "c68/count.inc"
