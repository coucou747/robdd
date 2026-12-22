# C68MT

`Robdds.C68MT.Make(Config)(Var)` est une adaptation de C68, conforme à
`Intf.S`, avec feuilles de vérité 64 bits et arêtes complémentées. Son moteur
natif partage un seul graphe canonique et les caches entre tous les travailleurs
et tous les domaines OCaml du processus.

```ocaml
module Config = struct
  let workers = 4
  let segments = 256
end
module B = Robdds.C68MT.Make(Config)(Variables)
let result = B.and_exists selected (B.conj operands) constraint_bdd
```

L'application du foncteur initialise le moteur avant ses constantes. Les
applications suivantes doivent demander exactement la même configuration,
sinon `Invalid_argument` est levée. `workers` est le nombre total de threads
natifs de calcul (1 à 1024), sans compter les domaines appelants. `segments`
est une puissance de deux comprise entre 1 et 1 048 576. Un échec d'allocation
ou de création partielle du pool remonte comme `Out_of_memory`, après arrêt
et nettoyage des threads déjà créés. Le moteur vit jusqu'à la fin du processus ;
il n'existe pas de réinitialisation ni d'arrêt avec des racines encore détenues.

Les indices sur **16 bits** couvrent **65 536 variables** (0 à 65 535),
avec les mêmes nœuds de **32 octets**. L’[étude de disposition](c68mt/VARIABLES_16BIT.md)
explique le choix initial. C68 et C68-noalloc conservent leurs indices sur 8 bits.

Les contextes d’opération gardent des bitmaps compacts pour les 256 premiers
indices et empruntent les listes triées pour les autres ; un minimum remplace
le tableau des préfixes. Sur x86-64, un contexte par appel passe de 1 104 à
120 octets. Les instantanés des trois caches de transformation
occupent environ 48 Kio fixes, indépendamment du nombre de nœuds. Les appels
sur les petits ensembles ne comparent que les mots utiles.

Le GC marque sans allocation par inversion temporaire et restauration des
arêtes pendant l’arrêt des mutateurs. Les opérations binaires basculent sur
une pile explicite après un préfixe récursif borné ; les parcours des graphes
dont l’indice maximal dépasse 255 utilisent `wide.inc`. Leurs piles et mémos
sont alloués à la demande dans le budget natif et libérés sur succès ou erreur.
La taille d’un nœud reste constante ; la mémoire totale dépend toujours du
graphe, des caches et des parcours en cours.

## Base C68 et adaptations

`c68mt/engine.inc` reprend les types et les fonctions de `c68/engine.inc` : feuilles,
égalité, négation, hash des nœuds, normalisation de `make`, `and_body68`,
`and_tab_`/`and_tab`/`multi_and`, AndExists et polarity_flip. Le comptage,
le renommage et la collecte du support utilisent les parcours parallèles de
`c68mt/walk.inc`, avec les mêmes conventions fonctionnelles que C68.

Sur la cible x86-64, une valeur `robdd_i` occupe **16 octets** et un nœud
`robdd_s` **32 octets**. Les deux charges utiles de branche restent alignées
sur 8 octets ; leurs deux octets de tags sont regroupés après les charges
utiles. Cela évite le padding des deux valeurs de 16 octets imbriquées dans
les nœuds de C68, qui restent à 40 octets. Les accesseurs reconstruisent une
valeur sans indirection supplémentaire et masquent les bits internes du GC.
Des assertions à la compilation et `stats.node_bytes` contrôlent ce format.
Le champ `variable`, sur 16 bits à l’offset 26, utilise le padding existant.
`nref_var` conserve les 24 bits de références atomiques ; son bit 24 indique
un emplacement occupé, même si ce descendant n’a aucune référence explicite. `uid` reste sur 32 bits, non recyclé ; l’épuisement
remonte comme échec contrôlé avant tout débordement.

`c68mt/runtime.inc` inclut les adaptations de concurrence, séparées dans
`runtime/state.inc`, `values.inc`, `memory.inc`, `intern.inc`, `cache.inc`,
`context.inc`, `scheduler.inc` et `config.inc` : stockage des
segments et des caches, interning partagé après normalisation, allocation,
récupération et pool. Les tables segmentées utilisent leur propre stockage
à sondage ouvert ; elles remplacent la table unique khash monolithique et
les générations monolithiques de C68. Les caches AndExists, polarity_flip,
AndExistsFlip et AndExistsAssign conservent des contextes exacts, de quatre
emplacements initiaux à 256 par opération. Les bitmaps sont alloués à la
demande. Un changement d’ensemble de variables réutilise un contexte présent,
agrandit le répertoire ou évince les entrées du contexte le moins récemment utilisé.

Le comptage de références immédiat de C68 devient une protection des racines
et intermédiaires : les enfants sont tracés par le GC global. La libération
physique est différée jusqu’à une collection sûre. Ce changement de durée de
vie est nécessaire aux lectures et à l’interning concurrents ; il ne change
ni la représentation logique ni la normalisation des ROBDD.

Le multi-AND conserve le tri par indice décroissant et la réduction équilibrée
de C68 à l’intérieur de chaque partition. Son lanceur organise uniquement les
partitions utiles selon les règles ci-dessous.

## Placement des threads

À l’initialisation sous Linux, C68MT lit le masque d’affinité autorisé du
thread appelant et la topologie des CPU correspondants. Il choisit le socket
ayant le plus de cœurs physiques disponibles, puis le plus de CPU logiques ;
à égalité, l’identifiant de socket le plus petit. Il n’utilise aucun CPU hors
du masque reçu. Les identifiants de CPU peuvent être non contigus et dépasser
1023 : les masques sont dimensionnés dynamiquement.

Chaque worker est épinglé à un CPU dès sa création, via les attributs pthread.
La répartition utilise d’abord un CPU par cœur physique, puis les frères SMT.
Si le nombre demandé dépasse les CPU logiques disponibles sur ce socket, les
workers partagent ces CPU en tour de rôle ; leur nombre ne change pas et ils
ne débordent pas sur un autre socket.

Le thread qui initialise le moteur est limité au même ensemble de CPU que
les workers pour maintenir les appels OCaml séquentiels et les premières
allocations natives sur ce socket. Les autres threads déjà existants ne sont
pas modifiés. Un échec d’initialisation restaure son masque initial. Si la
topologie ou l’affinité ne peut pas être appliquée, l’initialisation échoue
explicitement ; elle ne continue pas avec des workers non placés. Le retour
natif 3 désigne cette erreur, distincte de l’échec mémoire/thread (2).

`stats.socket_id`, `socket_physical_cores`, `socket_logical_cpus` et
`worker_stats.(i).cpu_id` exposent la sélection et les CPU attribués. Les champs
de comptage de cœurs concernent le socket dans le masque initial, avant la
réduction du masque du thread appelant. Ils ne décrivent pas les autres
sockets de la machine. Les nœuds et entrées de cache gardent leurs formats.

## Calcul et synchronisation

La table unique possède une vraie table indépendante par segment, avec son
mutex. Chacun des trois caches possède aussi son propre mutex dans chaque
segment : les recherches AND, AndExists et polarity_flip ne prennent pas le
verrou de la table unique ni celui d’un autre cache. Le hash de la clé choisit le segment ; les autres bits servent au
placement dans la table. Le nombre de segments est une puissance de deux :
son logarithme est calculé à l’initialisation, puis un décalage remplace la
division dans les recherches et les rehashs. Les créations concurrentes du même triplet normalisé
retournent le même nœud. Les capacités de remplacement sont réservées et
allouées hors verrou ; la recherche est refaite avant publication. Le rehash
sous verrou n'alloue pas et ne demande jamais de GC.

Chaque case de la table unique reste un mot de 8 octets. Les trois bits bas,
libres grâce à l’alignement des nœuds, stockent une courte empreinte issue des
trois bits hauts du hash. Une empreinte différente évite de lire le nœud lors
d’un sondage. Après correspondance de l’empreinte, la variable et les deux
branches sont comparées complètement pour préserver l’identité canonique.
Les pointeurs de BDD restent ordinaires ; les mots de la table sont décodés
avant accès au nœud. Les croissances conservent l’empreinte et le GC la
recalcule lors de la reconstruction. Les nœuds occupent 32 octets.

AND et AndExists ne soumettent du travail au pool que lorsque l'indice maximal
des opérandes dépasse strictement 30 (`MT_PARALLEL_THRESHOLD`, défini une seule
fois dans `c68mt/runtime/state.inc`). À partir de ce seuil, leurs branches
peuvent se répartir entre travailleurs ; à l'indice 30 ou moins, le calcul reste
dans le thread appelant, sans soumission même pour l'appel racine. Les cas
élémentaires et les résultats déjà en cache sont résolus avant toute soumission,
y compris au-dessus de 30. Une branche récursive déjà résolue ne devient donc
pas une tâche ; le multi-AND ne publie que ses partitions utiles.

Le chemin local de `mt_pair` est choisi avant la préparation du descripteur et
le prétest du cache d’une branche : sous le seuil, avec un seul travailleur ou
sans demande de travail non couverte par la file, il appelle directement la
récursion. Au-dessus de 30, les appels suivants peuvent à nouveau publier une
branche dès que des workers attendent. Il n’y a plus de coupure fixe après
`ceil(log2(4 * workers))` niveaux. Le seuil 30 demandé est conservé.

Le multi-AND organise lui-même des tours de réduction parallèles. Chaque
partition publiée regroupe au moins deux opérandes ; leur nombre est borné par
le nombre de workers et par la moitié du nombre d’opérandes du tour. Aucune
partition vide n’est créée. Les lots de deux ou trois opérandes et la
réduction finale utilisent une seule tâche du pool. Le calcul conserve ainsi
les réserves locales de nœuds et d’UID du worker, sans ajouter un thread
appelant en calcul aux workers occupés. Un opérande unique est simplement
retenu, sans réduction ni tâche.
Chaque partition est affectée à un worker distinct, y compris dans un lot
partiel ; la réduction finale reste sur le premier worker.
Les AND exécutés dans le pool peuvent à leur tour créer des sous-tâches
seulement au-dessus de l’indice 30.

Les appelants du pool attendent hors du moteur et du verrou du runtime OCaml.
Les travailleurs en attente reprennent d’abord leur branche attendue si elle
est encore en file, puis aident les sous-tâches du même calcul, indépendamment
de leur profondeur logique. Une marge de la moitié de la pile native est
conservée avant d’emprunter une autre branche ou de créer une sous-tâche ;
cette protection utilise les adresses des cadres C, séparément de la profondeur
du BDD. Les partitions racines ne sont jamais empruntées pendant une jonction.
Les demandes racines ordinaires sont accessibles à tout travailleur ; les
partitions du multi-AND et les demandes natives explicitement ciblées
conservent leur affinité.

Les workers garés dans le pool ou dans une jonction signalent leur demande
de travail. Les producteurs ne publient que si les tâches déjà en file dans
leur contexte ne couvrent pas cette demande. La condition est revérifiée sous
le mutex du pool avant publication. Le compteur de demande reste un signal
de répartition ; il ne sert pas de racine au GC.

Les sous-tâches récursives sont ajoutées en tête de la file commune : c’est
une pile LIFO, sans tri global par indice de variable. Lorsqu’aucune tâche
admissible n’est disponible, une jonction attend une notification d’arrivée
de travail ou de terminaison, au lieu de dormir par tranches fixes de 50 µs.
Elle se retire des participants actifs au GC avant de se garer, en conservant
ses intermédiaires protégés, et se réinscrit avant de reprendre le calcul.
Le prédicat d’attente et la publication des terminaisons sont synchronisés
par le mutex du pool pour éviter un réveil perdu. Le cas exceptionnel d’une
entrée native imbriquée conserve une attente courte avec points sûrs.
Chaque jonction garée enregistre sa propre condition sous le mutex du pool.
Une terminaison réveille uniquement les parents attendant cette tâche ; une
arrivée de travail notifie au plus un joiner admissible, en plus du signal au
pool. Les conditions des joiners sont retirées sous le même verrou avant leur
destruction. Les publications ne font plus de réveil collectif des joiners.

La file globale et chaque contexte autorisent au plus `4 * workers`
sous-tâches en attente. Une tâche rend sa place dès qu’elle est prise, avant
son exécution ; un parent suspendu ne consomme donc pas une place qui pourrait
alimenter un worker libre. Les tâches en cours s’exécutent sur le nombre fixe
de workers. Les cadres suspendus restent dans leurs piles natives, dont la
marge est vérifiée séparément. Une soumission refusée ne conserve aucune place.
Les lots racines ne consomment pas le quota récursif par contexte, mais sont
compris dans la borne de la file globale. La fin d’un calcul est toujours
attendue via ses tâches, et non via le nombre d’entrées restant dans la file.

Les partitions et les tours d’un multi-AND partagent le contexte et réutilisent
les places dès que les workers prennent les tâches.

Le multi-AND publie chaque lot complet puis notifie uniquement les workers
qui ont reçu une partition. Chaque worker possède sa propre condition,
séparée des autres par un alignement de 64 octets avec une allocation
compatible. Les branches récursives notifient un worker en attente, en
privilégiant les premières voies CPU. Les racines binaires non ciblées gardent
leur politique de notification de tous les workers en attente. Le prédicat de
sommeil et les notifications sont protégés par le mutex du pool, comme la
publication des tâches : aucun réveil ne peut être perdu entre la vérification
de la file et l’attente. Les notifications ciblées gardent l’affinité des
réserves locales sans réveil collectif. Les conditions et leur padding sont
comptabilisés dans le budget et libérés après jonction des threads lors d’un
échec d’initialisation. Aucun thread n’est créé par opération.

Le comptage historique `count`, le renommage et la collecte du support utilisent le pool existant.
Au-dessus de la variable 30, un parcours propose une branche à un worker
inoccupé et traite l’autre localement. Les branches déjà mémorisées sont
résolues avant la création d’une tâche. Les mêmes limites de demande et de pile
que pour AND s’appliquent. Un appel sans possibilité de fork (un seul
worker, support sous le seuil, ou réentrée locale) utilise le même mémo
segmenté sans synchronisation des accès ordinaires : ce temporaire
n’a qu’un seul mutateur. Une réentrée native déjà active reste locale pour
éviter d’attendre le pool tout en participant à la barrière GC.

Chaque appel possède un mémo partagé entre ses workers, réparti selon
`segments`. Pour le support et le renommage, les recherches et insertions ordinaires utilisent des accès
atomiques et CAS, sans mutex de segment. Les entrées immuables font 24 octets ;
les slots contiennent leurs pointeurs. Seule la croissance gèle un segment :
les pointeurs de protection de chaque worker permettent d’attendre les accès
en cours avant de remplacer et libérer le tableau de slots. Les autres
segments restent accessibles. Les métadonnées de segments et de workers sont
alignées sur 64 octets. Les entrées sont allouées par blocs privés aux workers,
sans recopier le mémo complet pour chacun.

Le mémo de comptage place directement les paires identifiant/nombre dans des
slots de 16 octets. En parallèle, ses accès utilisent de courtes sections
critiques par segment, sans allocation ni point de suspension sous verrou.
Les tableaux peuvent ainsi être vidés par un GC complet, même au milieu du
comptage. Leur agrandissement et leur remplacement allouent hors verrou ; un
refus d’agrandissement peut conduire à une petite table et à des recalculs.

`count_nodes` utilise aussi le pool existant et un cache partagé propre à
l'appel, mais mémorise les identifiants des nœuds déjà visités. Une insertion
atomique réussie autorise un seul worker à compter et parcourir ce nœud ; les
compteurs privés des workers sont additionnés après jonction. Les polarités
d'une même adresse comptent une seule fois, les terminaux et tables compactes
ne comptent pas. Le cache et ses blocs sont libérés à la fin de l'appel, y
compris en cas d'échec. Contrairement au mémo numérique de `count`, ce cache
de visite reste intact pendant les GC : le purger pourrait compter deux fois
un sous-graphe. Ses allocations participent au budget natif.

La collecte du support visite chaque nœud physique une fois et fusionne les
bitsets locaux après jonction. Le comptage mémorise le nombre d’affectations
du nœud physique ; les arêtes complémentaires en déduisent leur compte par
soustraction, avec la même arithmétique modulo 64 bits et les mêmes domaines
explicites que C68. Le renommage partage aussi les résultats des deux polarités.
Ses résultats mémorisés restent protégés par des références atomiques pendant
les GC. Il valide l’ordre du support réellement présent, libère le mémo de
support avant de transformer, et retourne le support original pour reconstruire
les métadonnées OCaml. Un renommage inchangé réutilise directement la racine.
Les mémos de support et de renommage sont conservés pendant l’appel et libérés
après jonction des tâches. Le mémo de comptage est également libéré à la fin,
mais ses entrées peuvent être purgées plus tôt sous pression mémoire.

Toutes ces allocations et leur padding entrent dans le budget natif. Elles
demandent la récupération standard : purge des générations `old` d’AND et
AndExists, nouvelle tentative, puis récupération complète si nécessaire.
Un refus persistant arrête le parcours avec une erreur mémoire, sans
recommencer un agrandissement à chaque nœud ni poursuivre sans mémo. Ancien et
nouveau tableaux de slots sont comptés simultanément pendant la croissance.

Polarity_flip et suppression de variables restent séquentiels, natifs et sûrs
pendant les calculs parallèles. La suppression utilise encore les mémos khash
locaux avec récupération mémoire et arrêt après refus persistant. Les buffers
de clés, valeurs et flags sont alloués sans remplissage initial inutile.
Les stubs libèrent le verrou du runtime OCaml pendant ces parcours.
Les backends historiques conservent leur verrou et leur comportement.

## Caches

Quatre caches distincts AND, AndExists, polarity_flip et AndExistsFlip possèdent chacun deux
générations par segment. La clé temporaire de requête fait **24 octets** :
identités non recyclées des opérandes, polarités et opération. L’entrée
persistante fait **40 octets**, avec le hash complet, l’état, les
polarités, les deux identités et le résultat. L’opération est implicite dans
le cache choisi et n’est plus dupliquée dans les entrées. Les tags de clé
contiennent aussi le numéro du contexte, sans agrandir les entrées. Les bitmaps
sont comparés exactement à la frontière de l’appel. Les deux
bits de tags du résultat partagent le mot de contrôle avec l’état du slot ;
seule sa charge utile de 8 octets est stockée après les identités. Les tags
de clé gardent leurs 32 bits. Les transferts et tombstones préservent les
tags du résultat et la propriété de sa référence protégée.

Le hash et l’état occupent le préfixe de contrôle de 16 octets. Le sondage
rejette d’abord un hash différent, puis vérifie la clé complète afin de gérer
les collisions. AND, AndExists et polarity_flip conservent le hash de leur
recherche jusqu’à l’insertion. Les rehashs déplacent les entrées avec leur
hash mémorisé ; ils n’ont plus à le recalculer.

Les conteneurs de caches et de segments sont alignés sur 64 octets par défaut.
L’allocation du tableau des segments réserve aussi le padding nécessaire et
conserve son pointeur d’origine pour la libération et la comptabilité. Les
entrées occupent 40 octets et les nœuds 32. Les bitmaps des contextes sont
comptabilisés dans le budget natif. Leur enveloppe cumulée est de 1 % de la
limite native, plafonnée à 16 Mio et répartie entre les caches contextuels.
Une simple déclaration d’alignement sans allocation compatible ne suffirait pas.

À l’entrée d’AndExists, l’ensemble de variables est normalisé et comparé aux
contextes conservés pour cette opération. Un contexte présent conserve
ses générations ; un nouveau contexte peut agrandir le répertoire par
doublements jusqu’à 256 emplacements, dans son enveloppe mémoire. Un
remplacement évince les seules entrées du contexte le moins récemment
utilisé dans `new` et `old`. Un refus d’allocation peut désactiver
temporairement le cache contextuel sans empêcher le calcul.
La suppression dans la génération récente referme les chaînes de sondage par
déplacement des entrées, sans allocation, et libère chaque référence exactement
une fois. Son taux d’occupation reste ainsi celui des entrées vivantes. La
génération ancienne, qui ne reçoit aucune insertion, conserve des tombstones ;
une génération vide est remise à zéro.
Deux contextes qui ne diffèrent qu’au-dessus des racines réutilisent aussi le
même cache de suffixe. Leur premier bit différent est calculé à la préparation ;
les recherches utilisent une table directe pour les indices sous 256 et une
recherche dichotomique parmi les seuils pour les autres indices. Polarity_flip,
AndExistsFlip et AndExistsAssign suivent la même politique, avec leurs caches
et verrous propres. Le GC complet libère les répertoires inactifs après la
purge des résultats, et préserve le répertoire d’une opération en cours.

`and_exists_many` prépare un contexte une seule fois pour le lot et partage ses
caches entre les racines. La variante bornée renvoie le préfixe terminé du lot.
AndExistsFlip dispose d’une variante bornée et d’un parcours natif pour les
transferts ordonnés non adjacents. Les affectations fusionnées lisent les
sources avant projection et l’exclusion dans le repère cible. Les cubes
complets permettent d’écarter les états connus pendant le parcours. Ces
parcours natifs utilisent une pile explicite, un cache persistant pour les
affectations simples et un mémo local récupérable pour l’exclusion et le
renommage général. Les callbacks OCaml personnalisés gardent le parcours
d’affectation avec contrôle à chaque étape. Les transferts de plusieurs
racines et `close_below` partagent encore leurs mémos OCaml de suffixes.

Les statistiques version 5 exposent les appels par variante, la capacité,
l’occupation et la mémoire des répertoires, les remplacements et les refus.
Le décodeur Python accepte également les anciens formats.

`C68MT.with_deadline ~seconds` installe une échéance monotone locale à l’appelant.
Les contextes d’opération la partagent avec leurs workers ; une portée imbriquée
ne peut pas prolonger la portée englobante. Les parcours C vérifient l’échéance
aux points sûrs et marquent leur contexte en échec avant de dérouler leur
nettoyage. Les tâches sont rejointes avant de remonter `Deadline_exceeded` à
OCaml. Les références temporaires sont libérées et les résultats incomplets ne
sont pas insérés en cache ; les résultats complets déjà mémorisés restent
réutilisables. L’exception est distincte d’`Out_of_memory`. Les sections de
maintenance et de collecte en cours terminent leur travail avant le retour.

MCC conserve une instance native typée entre les tentatives adaptatives. Les
checkpoints atteints et les blocs fermés sont transférés dans le nouvel encodage
avec insertion des nouveaux bits à zéro. Un changement de backend abandonne le
checkpoint ; aucune coercition de type n’est nécessaire.

L’usage OCaml monothread ne lance qu’une opération externe à la fois ; son
calcul C reste parallèle. Un verrou d’entrée par opération à contexte protège
aussi les éventuels appelants natifs ou domaines concurrents : il est acquis
avant l’enregistrement comme participant au GC et conservé jusqu’à la fin
des tâches de cet appel. Les workers ne le prennent jamais. AndExists et
polarity_flip ont des verrous d’entrée distincts.

Les verrous des tables tentent d’abord une acquisition immédiate ; leurs
compteurs d’attente ne chronomètrent que les acquisitions ayant rencontré un
verrou occupé. Les statistiques agrégées par segment sont calculées au snapshot
à partir des compteurs propres aux tables, sans compteur partagé modifié par
plusieurs verrous indépendants.

Une recherche protège le résultat avant de quitter le verrou. Les hits `old`
sont promus lorsque `new` dispose de place, avec un tombstone préservant les
chaînes de sondage. Les agrandissements et promotions transfèrent les
références déjà possédées par le cache : les entrées déplacées ne subissent
pas une paire retenue/libération atomique. Un ancien stockage de rehash est
libéré sans libérer ses résultats ; une génération évincée conserve la
libération normale de ses références. Le cache grandit progressivement ; à défaut, une petite
table préallouée hors verrou permet une rotation locale. Les allocations
optionnelles qui échouent encore après la tentative de rotation locale
déclenchent une récupération des générations `old` hors verrou, puis une
nouvelle tentative. Atteindre la cible de croissance ne provoque donc pas
à lui seul un arrêt global. Un cache peut ensuite renoncer à l’insertion.
Une opération dont le contexte est en échec ne mémorise jamais son résultat
provisoire dans le cache.

## Références et GC

Chaque résultat natif possède une référence atomique de protection, y compris
les racines OCaml, les résultats de tâches et les intermédiaires récursifs.
Les enfants sont des arêtes immuables tracées par le GC, pas des références
comptées. Un opérande de tâche emprunté reste accessible depuis ses parents
protégés jusqu'à la jonction. Une table unique ne retient pas ses nœuds.

Le collecteur stop-the-world suspend tous les participants aux points sûrs,
sans verrou de segment détenu. Les threads inactifs ou en attente d'une demande
racine ne sont pas des participants actifs. Il invalide les trois caches,
marque depuis les références protégées, reconstruit les tables uniques sans
allocation et restitue les slabs entièrement libres. Les réservations de
nœuds non encore internés sont protégées et tracées, mais jamais publiées par
le collecteur.

`mt_safe()` lit d’abord le drapeau atomique `mt.collecting`. Sans demande de
pause, il retourne sans prendre de mutex. Lors d’un GC ou d’un snapshot, il
prend `world_lock`, se retire des participants actifs et attend la reprise.
`mt_enter` et `mt_leave` prennent, eux, ce verrou pour enregistrer les entrées
et sorties des participants ; ils ne sont pas exécutés à chaque nœud récursif.
Un worker reste participant lorsqu’il enchaîne des tâches déjà disponibles,
avec un point sûr entre elles hors du verrou du pool. Il se retire avant de
se garer et revérifie la file avant le sommeil. Une sortie ne notifie le
rendez-vous que si une collecte ou un snapshot attend le dernier participant.

Les points sûrs des AND/AndExists sont placés avant l’expansion d’un cache
manqué. Les cas triviaux et les hits retournent en temps borné sans ce contrôle.
`make` ne contrôle plus le drapeau avant ses chemins table ou réduction : ils
sont bornés et sans allocation, et l’internement binaire conserve le contrôle
dans sa boucle de tentative. Il faut garder le point avant la récursion : un
long calcul peut réduire tous ses résultats à des constantes et ne jamais
atteindre l’internement. Les parcours de lecture, les transformations et les
attentes conservent leurs propres points sûrs.

Les slabs ont 256 emplacements. Chaque travailleur peut réserver localement
au plus 15 emplacements libres ; le collecteur révoque ces réserves avant de
reconstruire les listes libres. Les identifiants 32 bits ne sont pas réutilisés,
même lorsque les adresses le sont. Ils sont distribués par blocs aux travailleurs.
Les deux charges utiles et les tags du nœud sont stockés séparément.
Deux bits inutilisés du tag de la branche haute portent les états interne « publié » et « marqué ». Ils ne
modifient pas les deux bits logiques table/binaire et négation. La marque est
modifiée uniquement pendant l’arrêt global ; les tags des deux branches sont
nettoyés avant publication d’un nœud. Les slots libres réutilisent le stockage
de la branche basse pour leur chaînage et gardent un en-tête nul. Aucun champ
supplémentaire n’est ajouté au nœud vivant. Tout parcours brut, y compris les
oracles C de test, doit participer au protocole `mt_enter`/`mt_leave`.

`Robdds.C68MT.collect ()` force une collection et vide les caches, en préservant
les racines détenues et les opérations en cours. Une collecte est également
déclenchée lorsque les allocations indispensables n'entrent plus dans le budget.

## Budget et diagnostics

`ROBDD_C68MT_MEMORY_LIMIT=50Go` fixe le budget. Les entiers positifs en octets,
les unités décimales `Ko`…`Eo`/`KB`…`EB` et binaires `KiB`…`EiB` sont acceptés.
Espaces, signes, zéro et débordements sont rejetés. Le défaut est la moitié du
minimum entre RAM physique, limites cgroup v1/v2 détectées dans la hiérarchie
Linux et `RLIMIT_AS`. Les montages cgroup usuels sous `/sys/fs/cgroup` sont
inspectés, y compris les groupes parents du processus.

La comptabilité réserve les octets avant allocation sous une synchronisation
commune. Elle inclut le gestionnaire, les mutex, les tables, les slabs, les
boîtes de racines, les demandes, les mémos temporaires et les piles des threads
natifs (2 Mio plus une page de garde chacun). Ancienne et nouvelle capacité
sont comptées simultanément pendant un agrandissement. Les réserves locales
restent comptées dans leurs slabs.

Une réserve de 10 % est inaccessible aux caches. Chaque nouvelle réservation
de cache doit tenir dans un huitième du solde global après cette réserve, au
moment même de la réservation. Les besoins indispensables peuvent utiliser
la réserve. Sous pression, un seul coordinateur purge les générations `old`,
puis tous les caches et les nœuds morts avant de retenter l'allocation. Un échec
persistant fait échouer proprement l'opération après jonction de ses tâches.

Une purge des seules générations
`old` ne provoque un rendez-vous global que si un ancien tableau est encore
attaché à un cache. Un compteur atomique suit ces tableaux aux rotations,
changements de contexte et purges ; il compte aussi les tableaux vides avec
tombstones, qui occupent encore de la mémoire. L’admission est revérifiée sous
`world_lock` après les récupérations concurrentes. Si le petit tableau optionnel
de 16 entrées reste refusé après cette purge, le moteur peut vider les deux
générations des trois caches de tous les segments et effectuer un GC complet,
y compris lorsqu’aucune génération `old` n’existe. Les racines détenues et les
résultats intermédiaires des opérations en cours restent protégés. L’allocation
minimale est ensuite retentée ; si elle échoue encore, seule l’insertion dans
le cache est abandonnée, le résultat BDD reste utilisable.

Pour éviter une succession de GC à chaque insertion refusée, après un GC
complet cette récupération optionnelle attend de nouvelles réservations
indispensables ou une croissance nette des caches représentant au moins 1 %
du budget (avec un minimum de 64 Kio). Les demandes concurrentes partagent la récupération en cours. Cette
temporisation ne limite pas le GC demandé par une allocation indispensable
ni une collecte explicite.

Les mémos temporaires des comptages `count` en cours participent aussi au GC
complet : leurs tableaux sont libérés, puis les sous-comptages absents sont
recalculés. Ces mémos stockent uniquement des identifiants et des nombres,
sans retenir de nœuds BDD. Leur accès est protégé par segment, sans allocation
ni point de suspension sous verrou ; la purge globale ne laisse donc aucun
lecteur avec un tableau libéré. Ils restent distincts du mémo de support ou de
renommage, qui conserve son protocole de publication existant. Si même un
mémo minimal ne peut être réservé après récupération, le comptage échoue
proprement plutôt que de poursuivre sans aucune mémorisation.

Le plafond ne borne pas le RSS : le runtime OCaml, ses piles et les petits
buffers de marshaling des stubs, les métadonnées internes de malloc/pthread
et les buffers externes de diagnostic ne sont pas des allocations du moteur.
Les allocations du moteur passent par sa comptabilité, y compris les mémos
temporaires du comptage, du support et du renommage.

`Robdds.C68MT.stats ()` produit un instantané cohérent, avec une brève pause
sans purge. Il contient mémoire engagée et pic, refus de réservation, GC,
octets récupérés, tâches, créations dupliquées et statistiques par segment.
`segment.caches.(0/1/2/3/4)` correspond à AND/AndExists/polarity_flip/AndExistsFlip/AndExistsAssign. Les compteurs
incluent hits, misses, promotions, rotations, évictions, entrées et octets.
Les segments exposent également interning, sondages et attente des mutex.
`worker_stats` donne tâches et CPU par travailleur ; les slabs et emplacements
libres permettent d'estimer la fragmentation. Les compteurs sont cumulatifs.

`collections` compte les collections complètes ; `old_purges` comprend aussi
les purges des seules générations anciennes. `gc_ns` mesure le travail du
collecteur après le rendez-vous. `recovery_pause_ns` inclut le rendez-vous et
ce travail ; `recovery_wait_ns` isole le rendez-vous. Ces deux derniers
compteurs somment les pauses des coordinateurs, sans compter plusieurs fois
les attentes simultanées des travailleurs. Les snapshots sans purge sont
exclus de ces durées. Les attentes de mutex, mesurées par travailleur, peuvent
en revanche se chevaucher et ne s’additionnent pas au temps écoulé.


Les acquisitions disputées sont détaillées par table dans
`segment.unique_lock_contentions`, `segment.unique_lock_wait_ns`,
`segment.unique_max_lock_wait_ns`
et les champs correspondants de `segment.caches`. Les durées mesurent
l’acquisition, sans inclure le temps passé à tenir le verrou.

`ROBDD_C68MT_METRICS=1`, lu à l’initialisation, active les compteurs détaillés
exposés par `stats.metrics_enabled`, `stats.caller_activity` et
`stats.worker_stats.(i).activity` : entrées AND/AndExists, appels à `make`,
retenues/libérations binaires, prétests de cache, jonctions et attentes sur
condition. Les workers incrémentent leur propre zone ; les appelants utilisent
des compteurs atomiques. Sans cette option, ces compteurs restent nuls et leur
zone par worker n’est pas allouée. Le CPU par worker reste disponible.
`stats.worker_stats.(i).local_interned` compte les publications utilisant un
emplacement et un UID déjà réservés : elles évitent la seconde recherche et
la seconde acquisition du mutex de la table unique. Ce compteur réutilise le
padding des métriques et reste nul sans cette option.
`context_stats.(0/1/2/3)` décrit les comparaisons, changements et nettoyages des
contextes AndExists/polarity_flip/AndExistsFlip/AndExistsAssign, ainsi que
leur capacité, leur occupation, leur mémoire et leurs remplacements, même
sans compteurs détaillés.

Le suivi des performances est centralisé dans
[le document de métriques](../../../bench/c68mt_metrics.md) et
[son SVG](../../../bench/c68mt_metrics.svg). `bench/c68mt_metrics.py` met à jour
ces deux fichiers ; ses campagnes brutes et copies instrumentées restent sous
`/tmp`. Le profil CPU utilise une bibliothèque préchargée uniquement pendant
la mesure, sans changer les exécutables du moteur.

## Utilisation et vérification

```sh
dune exec bin/main.exe -- --implementation c68mt --workers 4 --segments 256 \
  --width 4 --height 3 --align 3 --gravity --c-stats
dune exec bench/king_rook_worker.exe -- c68mt --workers 4 --segments 256
dune exec bench/king_bishop_knight_worker.exe -- c68mt --workers 4 --max-plies 5
dune exec bench/material_worker.exe -- --implementation c68mt --workers 4 --material KQvK
```

`bin/chessSolve.exe` et le worker de qualification des symétries acceptent aussi
`--implementation c68mt`, `--workers` et `--segments`. Les exécutables existants
conservent leurs valeurs par défaut. Les profils historiques `--profile` et
`--perft` restent réservés aux backends déjà pris en charge ; c68MT possède ses
propres statistiques.

```sh
dune exec test/test_c68mt.exe
dune exec test/test_c68mt_internal.exe
cc -std=gnu11 -pthread -O1 -g -fsanitize=address,undefined \
  -fno-omit-frame-pointer -DC68MT_STANDALONE -Ilib/robdd/c \
  test/c/c68mt_probe.c -o /tmp/c68mt-asan
/tmp/c68mt-asan 4
# Vérification de concurrence séparée : remplacer address,undefined par thread.
dune build @all
python3 bench/c68mt_benchmark.py --output /tmp/c68mt-native.json
# Franchir le seuil AND/AndExists de 30 :
python3 bench/c68mt_benchmark.py --width 16 --depth 40 --output /tmp/c68mt-above30.json
# Mesurer comptage et renommage au-dessus du seuil de parallélisation :
python3 bench/c68mt_benchmark.py --workloads count rename --width 2048 --depth 48 \
  --workers 1 6 16 --output /tmp/c68mt-walks.json
# Fournir des lots utiles aux 16 travailleurs du multi-AND :
python3 bench/c68mt_benchmark.py --workloads multi_and --width 32 --depth 20 \
  --operands 32 --output /tmp/c68mt-multi32.json
python3 bench/c68mt_benchmark.py --workloads KQvK KRvK KBNvK connect4 \
  --workers 4 8 16 --timeout 45 --repeats 1 --output /tmp/c68mt-games.json
```

Le benchmark lance les processus successivement, compare les résultats à C68,
et conserve le temps mural, le CPU cumulé et le pic RSS via le superviseur
natif. Les cas natifs enregistrent aussi les tâches, travailleurs utilisés et
mémoire comptabilisée. Pour `count` et `rename`, `native.apply_seconds` mesure
les huit opérations sans leur validation, et `native.apply_worker_details`
isole les tâches et CPU de ces opérations. Le comptage de contrôle du renommage
est exclu de ces deux mesures. Les timeouts sont enregistrés, pas assimilés à une
validation. KBNvK utilise un horizon de cinq demi-coups par défaut ; `--full`
demande le point fixe. Les seuils de parallélisation sont des valeurs initiales,
pas une garantie d'accélération pour chaque charge ou chaque nombre de threads.

Les résultats ponctuels et les graphiques sont produits hors du dépôt, par
exemple sous `/tmp`. Le générateur SVG reçoit explicitement son entrée et sa
sortie ; il ne recrée pas de campagnes aux noms prédéfinis dans `bench`.

```sh
python3 bench/c68mt_plot.py --kind native \
  --input /tmp/c68mt-native.json --output /tmp/c68mt-native.svg
python3 bench/c68mt_plot.py --kind games \
  --input /tmp/c68mt-games.json --output /tmp/c68mt-games.svg
```

Pour comparer les moteurs, fixer le même budget natif, par exemple avec
`ROBDD_C68_MEMORY_LIMIT=2GiB` et `ROBDD_C68MT_MEMORY_LIMIT=2GiB`. La limite
virtuelle seule ne donne pas les mêmes budgets par défaut aux deux moteurs.
Les mesures de performance doivent porter sur la version à évaluer : les
résultats d’une ancienne variante ou d’un cas synthétique ne qualifient pas
les jeux complets.

Pour une campagne composée uniquement de jeux, le lanceur choisit par défaut
45 secondes et MT 4/8/16, avec C68 comme référence. Le graphique des jeux exclut
MT 1 et MT 2 et affiche le CPU cumulé en complément du temps écoulé.

### Permutation simultanée des paires

`swap_adjacent` échange les indices `i` et `i xor 1`. La correspondance OCaml
est explicite, réciproque et doit couvrir le support ; elle reconstruit les
métadonnées, sans modifier le contrat ordonné de `rename_variables`.
Le noyau réutilise le pool et le parcours parallèle, sans collecte préalable
du support. Il transpose les quatre cofacteurs de chaque paire, puis reconstruit
les deux niveaux dans l'ordre décroissant. Trois masques fixes permutent les
six variables des tables compactes. Les liens complémentés sont normalisés
pour la mémoïsation, puis réappliqués au résultat.

Le cache partagé appartient à cet appel uniquement. Chaque résultat publié
possède une référence ; les générations, blocs et références sont libérés
après jonction de toutes les tâches, même après un échec d'allocation. Ce cache
ne participe pas aux purges de récupération mémoire.

## Comptage exact et comptage fusionné des nœuds

`count_exact` utilise un parcours natif séquentiel direct, distinct du parcours
parallèle à arithmétique machine décrit plus haut. Le mémo local associe un
nœud physique à un entier de cinq mots, suffisant pour `2^256`. Les compléments
sont traités par soustraction au nombre total d’affectations du suffixe ; les
feuilles compactes utilisent leur popcount et les variables sautées un décalage
exact. Aucun enfant n’est matérialisé dans une poignée OCaml.

`count_exact_with_nodes` renvoie simultanément la cardinalité décimale et le
nombre de décisions physiques distinctes (la taille du mémo). Les feuilles
compactes ne sont pas des nœuds de décision. Les allocations temporaires passent
par le budget natif et sont libérées sur succès ou erreur. Ce mémo exact n’est
pas purgé en cours de parcours ; si son agrandissement ne peut être réservé
après récupération, l’appel signale un manque de mémoire. Les racines restent
protégées pendant les points de synchronisation avec le GC.

Les univers de plus de 256 variables, ou contenant des indices supérieurs à
255, passent par le compteur générique exact à grands entiers Zarith. Celui-ci
utilise des continuations explicites pour les chaînes profondes, sans élargir
chaque entrée du mémo natif. Le graphe reste celui de C68MT. Voir les
[mesures et tests MCC](../../../data_mcc/README.md).
