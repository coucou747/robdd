# MCC : état, résultats et prochaines étapes

[Chemins du solveur](#chemins-dexécution-du-solveur) · [Service mcc-bench](#service-mcc-bench) · [Choix du profil](#quel-profil-lancer-) · [Caches Table](#caches-et-pression-mémoire-de-table) · [Procédures actuelles](#procédures-actuelles)

## Chemins d’exécution du solveur

### Entrée P/T ou colorée

```mermaid
flowchart TD
  A["Modèle PNML, examen et propriétés éventuelles"] --> B{"Liveness coloré avec symétrie certifiée ?"}
  B -->|oui| C["Solveur coloré par quotient de couleurs"]
  B -->|sinon| D["Tentative P/T"]
  D -->|réseau P/T| E["Chemin P/T ci-dessous"]
  E -->|"Limite de variables et paire colorée admissible"| H["Projection colorée certifiée par emplacements"]
  D -->|réseau coloré| F{"OneSafe réfuté par le marquage initial ?"}
  F -->|oui| G["Contre-exemple immédiat"]
  F -->|sinon| I{"Projection par emplacements disponible pour l’examen ?"}
  I -->|oui| H
  I -->|sinon| J{"Stratégie colorée directe disponible ?"}
  J -->|StableMarking| K["Preuve par conservation du total d’une place"]
  J -->|StateSpace et petit graphe exact| L["Graphe coloré pondéré : quatre métriques"]
  J -->|sinon| N["Conversion et remappage des propriétés"]
  N --> E
```

Les chemins colorés automatiques demandent des bornes certifiées et
des diagnostics désactivés. Le repli depuis un P/T vers son modèle
coloré associé concerne `ReachabilityCardinality`,
`ReachabilityFireability`, `CTLCardinality` et `CTLFireability`.
Il exige un fichier de propriétés colorées associé et une projection
certifiée. Si la projection échoue, l’erreur de limite du solveur P/T
est conservée. Les compteurs fonctionnels colorés restent disponibles en
bibliothèque pour comparer les états et les blocages. Le choix automatique
`StateSpace` utilise un graphe exact pondéré ou le chemin P/T, qui fournissent
les quatre métriques MCC.
[Point d’entrée](../lib_mcc/solver.ml) · [Sélection colorée](../lib_mcc/colored_input.ml) · [Solveur coloré symbolique](../lib_mcc/colored_functional_symbolic.ml)

### Chemin P/T

```mermaid
flowchart TD
  A["Lecture PNML P/T"] --> B{"Sortie anticipée applicable ?"}
  B -->|oui| C["Témoin StableMarking, transition toujours franchissable ou résultat par orbites"]
  B -->|sinon| D{"Composantes indépendantes certifiées<br/>sur le réseau d’origine ou après réduction ?"}
  D -->|oui| DP["Résoudre chaque sous-problème sur son réseau P/T"]
  DP -->|examen entièrement résolu| E["Combiner les résultats, independent_components"]
  D -->|non| F{"Stratégie explicite manuelle ?"}
  DP -->|questions restantes| F
  F -->|oui| G["Exploration explicite pour StateSpace ou deadlock"]
  F -->|non| H["Sélection du profil et préparation symbolique"]
  H -->|certificat structurel ou comptage direct| I["Résultat sans compilation ROBDD"]
  H -->|plan symbolique| J["Réductions, layout et éventuel quotient de population certifié"]
  J --> K{"StateSpace et plan à deux modes retenu ?"}
  K -->|oui| L["Multispace avec encodages locaux"]
  L -->|résolution locale terminée| ML["Résultat multispace"]
  K -->|non| P{"Preuve ou témoin sans ROBDD ?"}
  L -->|domaine local dépassé ou mémoire épuisée| P
  P -->|oui| I
  P -->|non| M{"Plan global de plus de 10 000 variables ?"}
  M -->|oui| N["Limite du plan global, statut UNSUPPORTED"]
  M -->|non| O["C68MT jusqu’à 65 536 variables, Table au-delà"]
  O --> Q["Compilation ROBDD et relations paresseuses"]
  Q -->|LTL sur domaine entièrement certifié| R["Produit de Büchi à la volée"]
  Q -->|Reachability ou CTL ciblé sur domaine certifié| S["Sondes de témoins et points fixes arrière"]
  Q -->|autres cas| T["Exploration avant, propriétés ou comptages"]
  T -->|débordement de borne| H
```

#### Quand le solveur découpe le réseau en sous-problèmes

**Le découpage est tenté après la lecture du PNML P/T et les sorties
anticipées, avant le choix du profil global et du backend ROBDD.**
Avec `requests-ast=true` (par défaut), le solveur prépare le DAG des
questions de l’examen et cherche d’abord des composantes dans le réseau
P/T d’origine. Si la réduction structurelle prouve que certaines
transitions sont mortes, il retente la certification. Il adopte le
nouveau découpage lorsqu’il produit davantage de composantes.

La nouvelle partition conserve les places et les tirs vivants d’origine,
y compris les transitions distinctes de même effet. Les prédicats
`is-fireable` des sous-requêtes ignorent les transitions prouvées mortes.
Chaque transition sans arcs reste un tir global et ajoute un tir par
marquage au total `StateSpace`. Les témoins de blocage sont rejoués sur
le réseau d’origine.

| Examen | Condition et combinaison des résultats |
|---|---|
| `StateSpace` | Le découpage est tenté lorsque `strategy` diffère de `explicit` et que `multispace` diffère de `force`. Les comptes d’états sont multipliés. Les tirs locaux sont pondérés par les comptes d’états des autres composantes, puis additionnés. Les maxima de jetons par marquage sont additionnés, et le maximum par place est le plus grand des maxima locaux. |
| `UpperBounds` | Pour chaque somme de places, le solveur additionne les maxima calculés dans les composantes concernées. |
| `ReachabilityDeadlock` | Un blocage global est atteignable si chaque composante peut atteindre un blocage local. Le solveur concatène les séquences locales et rejoue chaque tir sur le réseau d’origine. Une preuve d’absence de blocage dans une composante suffit à répondre négativement. |
| `ReachabilityCardinality`, `ReachabilityFireability`, `CTLCardinality`, `CTLFireability` | Le solveur essaie les formules qui se ramènent à des sous-requêtes `EF` ou `AG` locales et combine leurs verdicts selon la formule d’origine. La résolution globale reçoit les formules restantes, y compris celles dont un sous-calcul local n’a pas donné de verdict. |

Quand `ReachabilityCardinality` contient uniquement des `EF` et des `AG`
sur des prédicats de marquage, les transitions qui laissent le marquage
identique sont écartées pour le découpage. Une formule qui concerne
plusieurs composantes peut ensuite être résolue sur la projection du
réseau qui contient ces seules composantes.

Pour `ReachabilityDeadlock`, une transition sans arcs est franchissable
à tout marquage. Le solveur répond donc négativement avant de construire
les sous-problèmes et enregistre la preuve `always_enabled_transition`.
Si un sous-calcul est inconcluant, le solveur peut encore conclure
négativement grâce à une autre composante. En l’absence de verdict
certain, il reprend sur le réseau entier.

Les diagnostics désactivent cette exécution par composantes. Les
sous-problèmes sont résolus séquentiellement, avec le budget commun de
l’essai. Par exemple, deux composantes indépendantes de 2 et 3 marquages
donnent 6 marquages au total. Le solveur peut calculer ce produit à
partir des deux explorations locales, sans construire le ROBDD des six
combinaisons. Dans un examen de propriétés mixte, les verdicts locaux
sont publiés dès qu’ils sont définitifs, puis le solveur global traite
les questions encore ouvertes.

Dans le JSON du solveur, `result.request_plan` décrit le plan proposé.
`certified_dead_transitions` indique combien de transitions mortes ont
été écartées du découpage retenu.
`result.implementation = "independent_components"` indique que les
sous-calculs ont fourni tous les résultats. Pour un examen mixte,
`request_plan.execution = "local_EF_AG_then_global"` et les compteurs
`local_properties` et `global_properties` indiquent la répartition.
`components` contient les mesures locales de `StateSpace`.
`component_profiles` contient celles des examens de propriétés.
[Certificat d’indépendance](../lib_mcc/problem_graph.ml) · [Exécution des sous-problèmes](../lib_mcc/solver.ml)

Plus tard, la stratégie `block-closure` peut grouper les transitions
pour accélérer un point fixe sur un seul espace d’états. `Multispace`
intervient aussi plus tard, sur un plan symbolique `StateSpace` à
deux modes qui échangent des états.

Le layout attribue les variables aux marquages courant et suivant et aux
temporaires. L’IR de dépendances décrit les lectures, les écritures, les
gardes et les contrôles de débordement. Les plans de relation ordonnent
les facteurs selon leurs supports et quantifient les variables dès leur
dernière utilisation. Les relations paresseuses sont construites à leur
première utilisation. Le checkpoint de début de résolution expose leurs
plans dans `assignment_fusion.plans` quand ils sont disponibles.

La limite de 10 000 variables est contrôlée avant la compilation du
ROBDD global P/T, après les preuves et témoins qui utilisent seulement
le réseau et sa réduction.
Si `multispace` est retenu, le moteur choisit le backend selon le budget
du plan local. Les tentatives sur un quotient de population exigent des
échanges vérifiés et la préservation des propriétés utilisées. Après un
débordement, le moteur peut abandonner le quotient, étendre les bornes ou
réutiliser les résultats d’un arbre de couverture selon l’examen.
[Sélection du profil](../lib_mcc/auto_strategy.ml) · [Compilation et exploration](../lib_mcc/symbolic.ml) · [Limites](../lib_mcc/config.ml)

`--workers` fixe aussi le nombre maximal de domaines OCaml pendant la
préparation et les recherches hors ROBDD. Sur les gros réseaux, les
passes indépendantes de réduction et le calcul des affectations du plan
peuvent se chevaucher. L’élimination creuse établit d’abord les pivots,
puis les colonnes libres sont résolues en parallèle. Apron reste sur le
domaine appelant. La normalisation enchaîne ses tours, en parallèle à
l’intérieur de chaque tour pour les projections, les doublons et les
correspondances. Les candidats de garde sont évalués par lots et le
solveur accepte les améliorations dans l’ordre de recherche.

Le dépliage coloré prépare des fragments par transition ou par plage de
liaisons pour une transition large. Le domaine appelant attribue les
identifiants et écrit les fragments dans l’ordre de parcours du PNML.
Le moteur repasse à l’écriture directe si un lot atteint le plafond des
fichiers temporaires.

Les recherches arrière partagent leurs index en lecture seule. Chaque
domaine garde ses files et ses mémos, et le domaine principal publie les
verdicts. Les domaines sont rejoints avant la compilation du ROBDD.
`--workers 1` exécute ces phases en séquentiel.

Pour `ReachabilityCardinality`, `ReachabilityFireability`,
`CTLCardinality` et `CTLFireability`, des bornes ou invariants certifiés
pour toutes les places permettent d’évaluer les propriétés sur le domaine
valide sans fermeture avant préalable, lorsque les diagnostics sont
désactivés. Le moteur peut chercher un témoin de blocage ou un
contre-exemple par exploration avant bornée. Pour un `EF` dont la cible
est un prédicat d’état, il peut essayer des ensembles amples de
transitions concrètes, puis affiner un cône d’influence. Un témoin est
constitué de tirs originaux. Une réponse négative par cette méthode
exige un cône fermé. Les autres formules de cette voie utilisent les
points fixes CTL avec arrêt dès que le verdict à l’initial est établi.
Une première passe bornée essaie chaque formule avant de reprendre les
points fixes restants. En LTL, le compilateur transmet chaque automate
au solveur dès sa construction pour permettre cette première passe
pendant que les automates suivants sont compilés. Avec quatre workers,
Spot peut compiler jusqu’à trois formules à la fois. Le résultat final
conserve l’ordre des propriétés dans le fichier d’entrée.
Les checkpoints indiquent l’opérateur, l’itération et le mode de
résolution sous `fixedpoint_operator`, `fixedpoint_iteration` et
`fixedpoint_resolution`. [Propriétés et cône d’influence](../lib_mcc/property.ml)

## Service `mcc-bench`

### Installation et démarrage

Le service tourne sous le compte utilisateur. Il lui faut Linux avec cgroup v2,
systemd 254 ou plus récent pour `DelegateSubgroup=`, huit cœurs physiques et
Spot épinglé. Les [commandes de compilation](#installer-compiler-et-lancer-les-tests-mcc)
et les [dépendances du moteur](#outils-externes) sont détaillées plus bas.

Depuis la racine du dépôt, compiler le moteur dans l’environnement opam puis
installer le service.

```sh
dune build bin/mcc.exe
./scripts/install_mcc_bench.sh
```

L’installateur télécharge le corpus 2026 si le reçu local manque, vérifie et
copie Spot dans le répertoire d’état, puis active et
démarre `mcc-bench.service`. Il active aussi le maintien du gestionnaire
systemd utilisateur après la déconnexion. Pour indiquer une autre installation
de Spot, passer son chemin dans `MCC_SPOT`. Par défaut, l’installateur le
cherche sous `/tmp/mcc-deps`, puis dans le `PATH`. La page et l’API sont accessibles
sur la machine qui héberge le service. [Page d’accueil](http://127.0.0.1:8765)

### Campagne de fond et tableau de bord

Deux créneaux parcourent les 25 389 couples modèle–examen du
[catalogue 2026](catalogue.json), puis rejouent les couples dont le dernier
essai de fond a échoué. À chaque passage, les couples avec une référence
exploitable passent d'abord. Les nouvelles tentatives se répartissent par
nombre d'essais de fond terminés, pour laisser avancer tous les couples.
Les demandes API gardent la priorité. Chaque créneau
dispose de quatre cœurs physiques distincts et de 16 Gio sans swap. Le
délai couvre la préparation et la résolution. Il est de 30 minutes pour
`ReachabilityDeadlock`, `OneSafe`, `StableMarking`, `QuasiLiveness` et
`Liveness` (`GlobalProperties`), et de 60 minutes pour les autres examens.
[Conditions du MCC 2026](https://mcc.lip6.fr/2026/pdf/rules.pdf)

La barre compte chaque couple une fois, selon son dernier résultat terminé,
essais API compris. Les catégories sont `success` (réussi), `timeout` (délai
atteint), `memory` (mémoire épuisée), `internal-fail` (autre échec, dont un
désaccord avec une référence) et `not-tested` (aucun résultat terminé).
Le tableau de bord affiche aussi les essais en cours, avec leur origine
(demande API ou campagne de fond), et les essais forcés en attente, dans
l’ordre où ils seront lancés. Chaque couple affiché renvoie à la fiche JSON
de son essai. Le tableau se rafraîchit toutes les cinq secondes. Les listes
`running` et `queued` sont disponibles en JSON avec les compteurs.

**Score temporaire** compte les réponses du dernier essai terminé de
chaque couple. Avec référence, il affiche les réponses concordantes /
fausses ou manquantes. Sans référence, il affiche les réponses calculées /
manquantes. Les couples sans essai terminé figurent dans **Non testés**.
Pour `StateSpace`, le compteur couvre les quatre valeurs demandées au MCC.
Chaque ligne indique le score testé global, le score des réponses sans
référence et les points avec leur maximum possible. Le niveau MCC mis en
surbrillance suit le score sans référence. Le [barème brut MCC](https://mcc.lip6.fr/2026/pdf/rules.pdf#page=8)
accorde les points d'une réponse juste et déduit deux fois ces points pour
une réponse fausse. Une réponse manquante vaut zéro. Sans référence, les
points affichés supposent que toutes les réponses calculées sont justes.

Le tableau affiche aussi les pourcentages de réponses réussies ou manquantes
et de points obtenus. Le bouton **Régressions** ouvre la liste latérale des
couples dont le dernier essai terminé a régressé par rapport au meilleur essai
antérieur compatible, archives incluses. Le total des points perdus additionne
les pertes sans les compenser par des améliorations ailleurs ; les points
potentiels sans référence sont indiqués séparément. Chaque ligne propose
**Comparer** (résultats, réponses et diagnostics avant/après) et **Relancer**
(avec les options du dernier essai). Les essais en attente ne masquent pas une
régression tant qu'un nouveau résultat n'est pas terminé.

Le solveur publie les réponses définitives au fil du calcul dans
`partial-result.json`. Le collecteur récupère ce fichier après un timeout,
un arrêt mémoire ou un rejet dû à la limite du nombre de variables.
Il vérifie les empreintes des entrées et compare les
réponses présentes aux références. Les réponses déjà établies alimentent
les compteurs même si le calcul global est interrompu. Le
statut d’origine reste disponible dans `solver_status` en cas de
désaccord. Les anciens journaux dépourvus de ce fichier ne permettent pas
de récupérer les réponses éventuellement établies avant l’arrêt.

```sh
curl -fsS http://127.0.0.1:8765/api/v1/summary
```

### Soumettre un essai et consulter le résultat

Envoyer une requête JSON à `POST /api/v1/tests` avec l’identifiant
`instance` du catalogue et le nom de l’examen `exam`.

```sh
curl -fsS -i http://127.0.0.1:8765/api/v1/tests \
  -H 'Content-Type: application/json' \
  -d '{"instance":"Parking-PT-208","exam":"StateSpace"}'
```

Le service renvoie immédiatement `202 Accepted` avec `id`, `url` et
`state`. La demande API la plus récente passe en tête des demandes en attente.
Une soumission peut interrompre les essais de fond en cours pour libérer
un créneau. Le service les remet en file et relance leur calcul à une
prochaine tentative. Les essais API en cours continuent. Conserver l’identifiant et reprendre le suivi à la notification
GNOME. Si la session GNOME est indisponible, la notification reste en attente.

Dans **Couverture du catalogue**, les boutons **Rejouer** ajoutent à la
file des essais forcés les couples dont le dernier essai terminé a le
statut sélectionné. Les couples déjà en attente ou en cours sont
comptés séparément. Les nouveaux essais prennent les prochains créneaux
libres et utilisent la stratégie automatique. L'API correspondante est
`POST /api/v1/tests/replay` avec un champ JSON `outcome` valant `timeout`,
`memory` ou `internal-fail`. Le résultat `202 Accepted` indique les nombres
`queued` et `already_active`.

Pour parcourir l’historique, `GET /api/v1/tests` renvoie une page d’essais,
du plus récent au plus ancien. Filtrer par `state` (`queued`, `running` ou
`finished`), `outcome` (`success`, `timeout`, `memory` ou `internal-fail`),
`instance`, `exam` ou `source` (`api` ou `background`). `limit` vaut de 1 à 100
et `offset` commence à zéro.
La réponse contient `total`, `limit`, `offset` et `jobs`, avec le résultat
complet de chaque essai terminé.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/tests?outcome=timeout&limit=20' \
  | python3 -m json.tool
```

**Archive data & restart** interrompt les essais en cours, conserve la campagne
avec ses résultats, son score, sa file et ses artefacts, puis démarre une
campagne vide. La couverture, le score, l’historique courant et le rejeu sont
calculés sur la nouvelle campagne. Le bouton d’effacement s’applique à la
campagne active.

`POST /api/v1/service/archive-and-restart` renvoie `202 Accepted` avec
l’identifiant et l’URL de l’archive, qui devient accessible après le
redémarrage. Les routes de consultation sont en lecture seule.

| Route GET | Contenu |
| --- | --- |
| `/api/v1/archives` | Liste des archives et aperçu de leurs scores |
| `/api/v1/archives/{archive}` | Date d’archivage et résumé figé |
| `/api/v1/archives/{archive}/summary` | Couverture, file et score au moment de l’archivage |
| `/api/v1/archives/{archive}/cases` | Couples et couverture, avec les filtres usuels |
| `/api/v1/archives/{archive}/tests` | Essais, avec les filtres et la pagination habituels |
| `/api/v1/archives/{archive}/tests/{id}` | Détail d’un essai |
| `/api/v1/archives/{archive}/tests/{id}/artifacts/{nom}` | Artefact d’une tentative |

### Régressions et comparaisons

Les trois routes suivantes sont en lecture seule et incluent les archives.

| Route GET | Contenu |
| --- | --- |
| `/api/v1/regressions` | Régressions des derniers essais terminés de la campagne active |
| `/api/v1/tests/compare?before={id}&after={id}` | Évolution entre deux essais terminés, actuels ou archivés |
| `/api/v1/campaigns/compare?before={archive}&after=active` | Comparaison des derniers résultats par couple dans deux campagnes |

Une régression correspond à la perte d'un succès, de réponses définitives ou
de points, à un changement contradictoire de réponses ou à un nouveau désaccord
avec une référence. Les variations de durée et de mémoire sont indiquées
séparément. Lorsque les empreintes des modèles ou propriétés sont connues et
incompatibles, les réponses et scores ne sont pas comparés. Une empreinte
manquante est signalée par `same_input: null`.

Pour chaque couple, `/api/v1/regressions` compare le dernier essai **terminé**
au meilleur résultat antérieur compatible, en tenant compte des archives.
Un essai en attente ou en cours ne masque donc pas une régression existante.
Les réponses contiennent `total`, `limit`, `offset` et `regressions`. Utiliser
`scope=history` pour inclure aussi les régressions historiques, `campaign={archive}`
pour arrêter la comparaison à cette archive et les filtres `instance`, `exam`,
`limit` (1–100) et `offset` pour parcourir les résultats.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/regressions?limit=100' | python3 -m json.tool
curl -fsS 'http://127.0.0.1:8765/api/v1/tests/compare?before=UUID1&after=UUID2' | python3 -m json.tool
```

La comparaison de deux essais présente leurs identifiants, provenance de build,
options, empreintes, statut, variations de durée et mémoire (`delta` et `ratio`),
réponses gagnées, perdues ou changées et scores si les références sont disponibles.
Les diagnostics contiennent aussi les compteurs ROBDD et la comparaison des
phases lorsque les fichiers de progression sont disponibles. Les deux essais
doivent être terminés (`409` dans le cas contraire).

La comparaison des campagnes accepte `active` pour la campagne courante et
les identifiants renvoyés par `/api/v1/archives` pour les campagnes archivées.
Elle utilise seulement le dernier essai terminé pour chaque couple dans chaque
campagne. Les couples présents dans une seule campagne ont une catégorie
`only-before` ou `only-after`. Le champ `counts` résume les classifications,
`cases` contient la page demandée. Utiliser `change=regression` ou
`change=improvement` pour filtrer les évolutions, y compris les résultats mixtes,
ainsi que `instance`, `exam`, `limit` et `offset`. Les totaux globaux de chaque
campagne (`campaign_totals`) utilisent les scores enregistrés lors de l'archivage
ou le score courant; les scores par couple sont calculés avec les références
chargées par le service.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/campaigns/compare?before=ARCHIVE_ID&after=active&change=regression' \
  | python3 -m json.tool
```

Le champ `id` d’un essai permet ensuite de consulter sa fiche directement.
Les fichiers de diagnostic d’une tentative sont accessibles sous
`/api/v1/tests/IDENTIFIANT/artifacts/NOM`. Les noms autorisés sont
`stdout.log`, `stderr.log`, `result.json`, `build.json`, `bfs-profile.json`,
`event-profile.json`, `image-cache-profile.json`, `ltl-profile.json`,
`ltl-schedule-profile.json`,
`bdd-roots-profile.json`, `progress.json`, `ctl-deadline-journal.jsonl`, `bound-history.json`,
`auto-strategy-history.json` et `partial-result.json`. Les paramètres `attempt` (positif, par défaut 1)
et `tail` (octets, de 1 à 1 048 576, par défaut 65 536) sélectionnent la
tentative et la fin du fichier. Un artefact absent renvoie `404`.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/tests/IDENTIFIANT/artifacts/stderr.log?attempt=1&tail=65536'
```

```sh
curl -fsS http://127.0.0.1:8765/api/v1/tests/IDENTIFIANT | python3 -m json.tool
```

Remplacer `IDENTIFIANT` par le champ `id` reçu. Le champ `state` vaut
`queued`, `running` ou `finished`. À la fin, `result.outcome` donne la
catégorie du tableau de bord et `result.solver` contient le statut précis
ainsi que le verdict ou le diagnostic du moteur. Les mesures disponibles,
les informations de build et le chemin des journaux figurent également sous
`result`. Un corps JSON invalide ou des options invalides renvoient
`400 Bad Request`. Un identifiant inconnu renvoie `404 Not Found`.

Le solveur Table publie ses compteurs dans `table_stats`. Le service les
expose sous `result.solver.result.table_stats` pour une résolution terminée
et sous `result.solver.table_stats` pour une interruption lorsqu’un
checkpoint Table ou un diagnostic du solveur est disponible. L’artefact
`progress.json` donne le dernier checkpoint. Les verdicts et mesures
exactes récupérés depuis `partial-result.json` suivent leur propre
validation par empreinte. [Caches et lecture des métriques Table](#caches-et-pression-mémoire-de-table)

Pendant la compilation des événements, le checkpoint indique la position
de la transition, son identifiant et l’étape de construction en cours.

Le profil automatique est utilisé par défaut. Le champ facultatif `options`
accepte les réglages suivants.

| Valeurs | Options |
| --- | --- |
| Booléens JSON | `auto-strat`, `diagnostics`, `profile-robdd-ops`, `seed-repeated-bounds`, `effect-fusion`, `event-groups-fixed` |
| Entiers positifs | `group`, `batch-limit`, `relation-group-divisor` |
| `"auto"`, entier positif ou nul, ou chaîne décimale équivalente | `bound` |
| Noms d’options du solveur | `strategy`, `encoding`, `order`, `relation`, `transition-repr`, `temporaries`, `event-order`, `event-groups`, `reduction`, `colored-engine` |

Pour `UpperBounds` sur un réseau coloré, `colored-engine=auto` commence
par chercher des témoins pour les plafonds certifiés. La recherche peut
utiliser un chemin du réseau agrégé, puis vérifie ses liaisons de couleurs
par rejeu dans le réseau original. Elle publie chaque borne prouvée avant
de choisir le moteur de repli. Avec une marge mémoire suffisante, un petit
dépliage et un plan coloré plus coûteux favorisent le P/T factorisé.
Dans les autres cas, l’auto-strat tente le ROBDD paramétré sous un budget
limité avant le dépliage P/T. Les modes `parametric`, `factored-unfold` et `unfold`
sélectionnent respectivement le moteur ROBDD, le dépliage avec
factorisation et le dépliage historique. Le choix de ce réglage conserve
le mode `auto-strat` du service lorsqu’il est le seul réglage donné.

L’ordre ROBDD par défaut est `transition-interleaved` : il rapproche les
groupes qui coapparaissent dans les supports de transition, puis entrelace
leurs bits. `transition-contiguous` conserve ce même classement des groupes,
avec tous les bits de chaque groupe consécutifs. Pour un domaine LTL strict,
le profil automatique choisit des champs contigus si la conjonction des
bornes indépendantes dépasse un million de nœuds théoriques. Les deux coûts
sont enregistrés dans l'historique de sélection.
La valeur de configuration `order=pnml` n’est plus acceptée ; les
références aux ordres PNML dans les résultats archivés décrivent les anciens
essais et restent inchangées.

En LTL, les équations de conservation denses restent utilisées dans
l'encodage quand un domaine par phases est certifié. Les propriétés
compatibles partagent leurs reprises. Pour quelques propriétés restantes,
le solveur peut choisir des contextes distincts si un ordre individuel
réduit sensiblement la portée de ses comparaisons. L'exploration globale
facultative commence après une première passe temporelle et reçoit au total
au plus 60 secondes et 5 % du budget du contexte.

`profile-robdd-ops=true` active les métriques natives en conservant la
stratégie normale. `diagnostics=true` demande des calculs de diagnostic
supplémentaires et modifie les optimisations de preuve.

`ctl-deadline-journal.jsonl` trace les tentatives CTL : propriété, numéro de
passe, budget OCaml, durée, motif de sortie et échéance monotone C68MT
demandée/effective. Le solveur ajoute aussi une ligne terminale sur les
échecs, y compris les exceptions internes. Il s'arrête avec `Failure` après
10 000 tentatives différées et écrit d'abord la tentative qui atteint ce seuil.

`effect-fusion` (activé par défaut) regroupe, pour les préimages CTL locales,
les transitions ayant le même effet exact sur le marquage et disjoint leurs
gardes avant le produit relationnel. Les gardes et identifiants originaux
restent disponibles pour les prédicats `fireable` et les témoins. Le mettre à
`false` permet une comparaison A/B avec le même profil et le même binaire.

Un réglage de stratégie ou de représentation sélectionne le profil manuel,
sauf si `auto-strat` est explicitement activé. Les limites de temps, de
mémoire et de cœurs sont fixées par le service. Pour essayer chaining avec
des bornes automatiques, envoyer par exemple cette requête.

```sh
curl -fsS -i http://127.0.0.1:8765/api/v1/tests \
  -H 'Content-Type: application/json' \
  -d '{"instance":"Parking-PT-208","exam":"StateSpace","options":{"strategy":"chaining","bound":"auto"}}'
```

### Mettre à jour le moteur et administrer le service

Pour tester une modification du moteur, relancer `dune build bin/mcc.exe`
avant de soumettre la demande. Chaque essai fige le binaire disponible
dans `_build/default/bin/mcc.exe` au démarrage. Le résultat et le journal
consignent le MD5 du binaire exécuté, sa date de modification en UTC, le
commit Git complet et l’indicateur de modifications locales observés dans
le dépôt au même moment.

La file et les résultats sont conservés dans `queue.sqlite3` sous
`${XDG_STATE_HOME:-$HOME/.local/state}/mcc-bench`. Les fichiers
`stdout.log`, `stderr.log`, `build.json` et, une fois l’essai terminé,
`result.json` se trouvent sous `runs/<id>/attempt-<numéro>/` dans ce
même répertoire. Au redémarrage, les essais interrompus reprennent depuis
la file avec leur identifiant d’origine et une nouvelle tentative.

```sh
systemctl --user status mcc-bench.service
journalctl --user -u mcc-bench.service -f
systemctl --user stop mcc-bench.service
systemctl --user start mcc-bench.service
```

Pour utiliser le moteur actuel, voir [le choix du profil](#quel-profil-lancer-)
et les [procédures actuelles](#procédures-actuelles). Les
[campagnes mesurées](#campagnes-mesurées) donnent des points de comparaison
datés. Les [priorités](#quoi-faire-ensuite-) décrivent les travaux encore
ouverts.

## Outils externes

| Outil | Quand le moteur l’utilise |
|---|---|
| **Spot 2.14.4** (`ltl2tgba`) | Pour les examens LTL, il traduit la négation de chaque formule en automate de Büchi. Le moteur construit ensuite le produit symbolique. |
| **Z3** (`z3` ou `libz3`) | Pour `ReachabilityCardinality` sur les réseaux colorés pris en charge, il cherche une contradiction entre les invariants et la cible d’une propriété. Cette étape est facultative. La recherche de témoins traite les cibles encore indécises. |
| **Apron/Polka 0.9.15** | Cette bibliothèque liée au moteur sert à découvrir des invariants non négatifs pour les réductions P/T. |

La version et les empreintes de Spot sont épinglées. `MCC_SPOT` permet
d’indiquer le chemin de `ltl2tgba`. `MCC_Z3` désigne un exécutable Z3, avec recherche dans le
`PATH` puis chargement de `libz3` sous Linux quand la variable est
absente. [Manifeste de Spot](converters.json) · [Preuves de cardinalité](#recherche-de-témoins-pour-reachabilitycardinality)

Python 3 exécute les scripts d’import et supervise les essais. Le
service `mcc-bench` s’appuie sur systemd et les cgroups v2 pour
appliquer les limites de ressources. **tedd** sert de référence pour
certains comptages. Les moteurs ROBDD **C68MT** et **Table** sont
implémentés dans le dépôt.

### Couverture des réseaux colorés

Le catalogue MCC 2026 contient **272 modèles colorés dans 29 familles**,
soit **3 536 couples modèle–examen**. Avant l’introduction du compilateur
OCaml, l’audit avec `--auto-strat` recensait 60 couples traités par
l’exploration colorée de FamilyReunion, 470 par un équivalent P/T officiel,
14 par le quotient de mémoire partagée et 2 992 dirigés vers `mcc-unfold`.
[Audit par couple et par examen](runs/colored-exam-coverage-v1/routes.json)

La bibliothèque [`colored_pnml`](../colored_pnml/) compile les domaines
finis, les produits, les partitions, les inscriptions de multisets et les
gardes des **272 fichiers colorés du catalogue**. L’import privilégie les
résolutions directes et les conversions vérifiées, puis déplie le réseau
P/T en flux. Il conserve la correspondance des places et des transitions
pour adapter les propriétés des 13 examens. Lorsque les inscriptions
prouvent qu’une place conserve son multiset initial, le déplieur s’en sert
pour éliminer les liaisons impossibles et omettre les couleurs absentes.
Le parseur accepte aussi la multiplicité implicite de 1 et les tuples dans
les gardes. L’énumération applique les égalités et les bornes obligatoires
aux domaines des variables avant de parcourir leurs couleurs.
Cette règle ramène `StateSpace` sur BART-COL-002 à 1,46 s pour
17 424 marquages et aucun blocage, contre 7,05 s avec le déplieur Go
dans la comparaison à une capacité de 16 Gio et un délai de 12 s.
[Comparaison BART](runs/native-colored-pnml-v1/cross-family-statespace/BART-COL-002/)

Les grands dépliages restent
soumis au budget de l’essai et à la taille du réseau P/T obtenu.
[Inventaire PNML](runs/colored-exam-coverage-v1/inputs.json) · [Validation du compilateur](runs/native-colored-pnml-v1/summary.json)

Avec `--auto-strat`, le moteur peut prouver `StableMarking` dès qu’une
place conserve un total constant (`colored_conserved_total`). Les compteurs
fonctionnels disponibles en bibliothèque explorent les marquages lorsqu’une
coordonnée de tuple identifie exactement un jeton dans chaque place et que
les transitions préservent ces clés. Ils trouvent les liaisons en joignant les
jetons présents sur les arcs d’entrée. L’ancien profil portait le nom
`colored_functional_coordinates` ; ces compteurs restent hors de la sélection
MCC `StateSpace` tant qu’ils ne fournissent pas les quatre métriques.

Ces compteurs directs détectent aussi des groupes de places
qui conservent exactement leur multiset de clés de couleur. Pour chaque
transition, il projette les inscriptions sur la clé, équilibre les
coefficients et vérifie la conservation du groupe. Un groupe est retenu
quand il couvre plus de 256 couleurs explicites et que les champs binaires
occupent au plus le quart de cette taille. Chaque clé réserve autant de
champs que son nombre initial de jetons. Les champs sont rangés par valeur
pour donner une représentation unique de chaque multiset. L’exploration
explicite partage les marquages constants et garde les places restantes
sous forme creuse. Le rapport indique `colored_conserved_groups`, la taille
des champs et les places résiduelles.

Sur VehicularWifi-COL-none, cette règle certifie deux stations de cinq
jetons. Elle représente les 33 256 couleurs des douze places du cycle de
vie en 150 bits. Cette largeur mesure le groupe encodé dans l’exploration
explicite. Les places auxiliaires sont stockées séparément. Un essai à
60 s enregistre au moins 2 146 305 marquages avec un pic RSS de 0,65 Gio
avant le timeout. [Essai StateSpace](runs/native-colored-pnml-v1/packed-colored-groups-v1/VehicularWifi-COL-none/result.json)

Dans la campagne colorée historique, sur TokenRing-COL-005, les 13 examens concordent avec le dépliage Go,
avec 166 marquages et aucun blocage. Sur TokenRing-COL-500,
`StableMarking` est prouvé en moins d’une seconde. `StateSpace` atteint
plus d’un million de marquages, avec un pic RSS de 0,70 Gio, avant la
limite de 30 secondes. Ces compteurs historiques fournissaient les états et
les blocages. Ils restent testés directement en bibliothèque ; leur sélection
automatique en `StateSpace` attend la prise en charge des quatre métriques MCC.
[Résultats historiques](runs/native-colored-pnml-v1/summary.json) · [Sélection colorée](../lib_mcc/colored_input.ml)

## Où trouver les résultats ?

| Dans Git | Sur la machine qui a lancé la campagne |
|---|---|
| Ce README, le catalogue, les [références de verdicts](references.json) et certains exports, par exemple le [rapport du pilote v4](analysis/pilot-2026-v4/report.json) et son [CSV](analysis/pilot-2026-v4/trials.csv). | `data_mcc/runs/<campagne>/` contient le plan, les résultats par essai et, selon le lanceur, le binaire, les profils et les journaux. |

La règle [`data_mcc/runs/` dans `.gitignore`](../.gitignore) date du
premier commit MCC, `efd5401` du 17 novembre 2026. Tous les liens
`runs/…` dans ce document pointent vers ces fichiers locaux. Pour les
ouvrir depuis un autre clone, il faut récupérer le dossier de campagne
ou rejouer les essais. Les exports versionnés sont repérables avec
`git ls-files data_mcc`.

## Quel profil lancer ?

**Pour laisser le moteur choisir, lancer avec `--auto-strat`.**

```sh
_build/default/bin/mcc.exe "$model" --exam StateSpace --auto-strat --timeout 120
```

Le profil est choisi à partir du modèle et de l’examen. Pour
`StateSpace`, un certificat NUPN vérifié et un encodage qui tient dans
C68MT donnent le profil BFS avec ordre `transition-interleaved` et masque fixe N/4. Sinon, le
solveur prépare le BFS local binaire avec réduction structurelle et
temporaires partagés. Il choisit la fermeture locale par composante
quand au moins 16 événements ont un support et que le plus grand
composant couvre au plus trois quarts de ces événements. La taille du
groupe suit le nombre d’événements du plus grand composant avant fusion
des affectations, de façon à contenir chaque composant entier. L’ordre `transition-interleaved` fait partie de ce profil dès la
première tentative. L’estimateur des gardes affines peut préciser le
motif affiché dans `auto_strategy`. Après extension des bornes, le
profil de reprise passe à chaining avec temporaires automatiques.
Lorsque le plan le justifie, la fermeture par composante ou par bandes
de support prend la priorité. Pour `ReachabilityFireability` au-delà
de 100 transitions, le profil privilégie les relations partitionnées.

Ce mode pilote l’algorithme d’exploration, l’encodage, l’ordre des
variables, la réduction, la relation et la disposition des temporaires.
Avec `--bound auto`, il amorce aussi les compteurs sans certificat si des
tirs répétés depuis le marquage initial révèlent un domaine plus grand.
L’option `--seed-repeated-bounds true` l’active en mode manuel et
`--seed-repeated-bounds false` permet de la désactiver en mode automatique.
Il conserve l’examen, les bornes demandées, les propriétés et les
limites d’exécution. `--analyze --auto-strat "$model"` donne une
prévision du premier choix. La section `auto_strategy` indique le
motif, les options appliquées et le moteur ROBDD dans l’analyse, dans
le résultat de résolution ou dans le dernier checkpoint disponible.
Les mesures sur les relations globales proviennent de comparaisons
après essai du BFS local. Leur choix reste manuel.

**Pour un premier essai manuel, partir du BFS local binaire avec
réduction structurelle, bornes automatiques, ordre dérivé des interactions
de transition puis entrelacement des bits, et temporaires partagés.**
C’est le profil le mieux éprouvé sur des familles et des examens variés
dans la campagne de rattrapage.

```sh
_build/default/bin/mcc.exe "$model" --exam StateSpace \
  --encoding binary --bound auto --reduction structural \
  --strategy bfs-frontier --relation local --transition-repr auto \
  --temporaries shared --order transition-interleaved --workers 4 --memory 16GiB --timeout 120
```

Pour préparer le choix, `_build/default/bin/mcc.exe --analyze "$model"`
compare les encodages et vérifie le certificat NUPN. Pour l’encodage
binaire, lire `layouts.binary.layout.required_variables`, qui inclut
les temporaires du profil analysé. Ajouter `--temporaries shared` à
l’analyse binaire pour mesurer exactement le profil de départ. Une
fois le plan calculé, le solveur
choisit C68MT jusqu’à **65 536 variables incluses**, puis Table au-delà.
Le choix est recalculé quand les bornes changent. `--analyze` affiche
le moteur prévu dans `implementation` et le résultat de résolution
indique le moteur utilisé dans `result.implementation`. Table travaille
sur un seul thread.

| Ce que montre le modèle ou le premier essai | Profil à privilégier | Résultat qui motive ce choix |
|---|---|---|
| L’examen est `StateSpace` et `layouts.nupn` annonce `PREPARED` avec C68MT. | Le profil automatique utilise `--encoding nupn --order transition-interleaved --relation groups-fixed-mask --relation-group-divisor 4 --temporaries auto`. | Le profil historique avec FORCE a obtenu 8 comptes vérifiés sur 12, dont 6 nouveaux pour le panel. |
| Les événements se répartissent en composants indépendants après réduction. | Activer `--auto-strat` pour choisir `block-closure` avec un groupe entier par composant. | BART-060 trouve ses 16 verdicts en 63,4 s avec le choix automatique. |
| La préparation reste dans une garde affine sur plusieurs compteurs binaires. | Le profil actuel `transition-interleaved` ordonne les groupes par interactions de transition puis entrelace leurs bits. Comparer un autre ordre seulement si le profilage indique encore un coût de préparation élevé. | Les anciens essais bit-interleaved donnent un point de comparaison, mais ne mesurent pas le nouvel ordre combiné. |
| La préparation termine, mais le BFS local expire pendant `solve`, en particulier après une extension de bornes. | Comparer à `--strategy chaining --temporaries auto`, en gardant le même budget. | Sur les anciens dépassements de borne, chaining a résolu 16 cas que BFS ne résolvait pas, et BFS en a résolu 4 que chaining ne résolvait pas. |
| Le BFS local expire et `layouts.binary.relation_layout.implementation` indique encore C68MT. | En second essai, comparer au BFS avec `--relation global --temporaries auto`. Commencer avec `bfs-frontier` ou rejouer `bfs-reached` sur une famille où il a déjà réussi. | Le pilote global a débloqué notamment CSRepetitions-03 et CircadianClock-000100. Le cadre complet peut coûter davantage en variables et en mémoire. |

Comparer les variantes au même délai et avec la même limite mémoire.
Pour un timeout, relever la phase du dernier checkpoint, puis le nombre
d’événements compilés en `prepare` ou les tours atteints en `solve`.
Pour identifier une garde bloquante, relancer la même commande avec
`MCC_PROFILE_EVENTS=1` et lire `event-profile.json` dans le répertoire
indiqué par `run_id`.
Les [profils détaillés](#méthodes-qui-ont-résolu-des-cas) donnent les options
complètes et expliquent les algorithmes.

### Options et méthodes remplacées

| Dans un rapport historique | Équivalent actuel |
|---|---|
| `--implementation c68mt` ou `--implementation table` | Le moteur choisit C68MT ou Table après réduction. Lire le choix dans `result.implementation`. |
| `--strategy saturation` | La fermeture hiérarchique correspond à `--strategy hierarchical-closure`. |
| Reconstruction du graphe explicite pour LTL | Le [produit de Büchi symbolique](#produit-de-büchi-symbolique) réutilise les ROBDD du solveur. |
| Comparaisons avec `--relation groups` à masques locaux | Le profil NUPN automatique utilise `groups-fixed-mask` à N/4. Les masques locaux restent disponibles pour les comparaisons manuelles. |

## Où en sommes-nous ?

Le dépôt contient un solveur ROBDD pour les réseaux de Petri P/T et une voie de
conversion vérifiée pour plusieurs modèles colorés. Le moteur sait traiter les
examens MCC StateSpace, ReachabilityDeadlock, génériques, Reachability, CTL et
LTL. Les bornes automatiques s’agrandissent à partir des témoins de débordement.
`StateSpace` ferme exactement l’ensemble des états atteignables avant de le
compter. Certains verdicts de propriétés peuvent être établis plus tôt par des
témoins. Le choix automatique entre C68MT et Table s’applique après le
calcul du nombre de variables, temporaires comprises.

Le produit de Büchi se calcule sur les ROBDD des marquages atteignables.
Sur les dix examens LTL de la campagne de 16 h qui expiraient pendant
les propriétés, six passent désormais. L’ancien graphe explicite a été
remplacé par le [produit symbolique](#produit-de-büchi-symbolique).

Le corpus 2026 contient 1 953 instances : 1 681 P/T et 272 colorées. Les
campagnes locales couvrent une partie de ce corpus. Les sweeps historiques
utilisaient des essais séquentiels de 30 secondes avec quatre workers et un
cgroup v2 de 16 Gio. Les campagnes ciblées récentes indiquent leur durée, leur
parallélisme et leur profil dans leurs rapports.

### Profil NUPN à masque fixe

Pour un modèle P/T dont les unités NUPN sont certifiées, le profil retenu pour
la campagne ciblée est C68MT, BFS sur la frontière, l’ordre FORCE et
`--relation groups-fixed-mask --relation-group-divisor 4`. Le moteur forme les
mêmes groupes que `groups` à N/4, puis complète chaque relation avec les
égalités courant–suivant nécessaires au masque commun. Il calcule une image
par relation et réunit les images. C68MT conserve ainsi le même contexte de
cache d’`AndExists` entre les groupes et les tours.

| Mesure | Résultat |
|---|---|
| [Comparaison des masques à groupes N/4 identiques](runs/nupn-fixed-mask-900s-v1/summary.json) | FireWire-17 atteint le tour 208 en 304,2 s à masque fixe contre 437,3 s à masques locaux. HealthRecord-17 atteint le tour 96 en 143,5 s contre 205,1 s. Les quatre essais expirent à 15 min. Le pic mémoire de FireWire passe de 8,19 à 11,60 Gio. |
| [Comparaison avec la relation globale](runs/nupn-global-cache-900s-v1/summary.json) | La relation globale contient 3 159 nœuds sur FireWire-17 et 5 672 sur HealthRecord-17. Le masque reste fixe et l’exploration atteint davantage de tours qu’avec N/4 à masques locaux. Les quatre essais expirent à 15 min. |
| [Plafonds de fusion avec masques locaux](runs/healthrecord16-group-limits-900s-v1/comparison.json) | HealthRecord-16 termine en 821,5 s à N/4 et 873,1 s à N/2. Les deux profils trouvent exactement 1 989 873 167 440 états. N/3 et la fusion par écritures identiques expirent à 15 min. Un [essai N/8](runs/healthrecord16-group-limit-eighth-900s-v1/summary.json) expire aussi. |

Pour les modèles au-delà de 256 variables, le pilote Table avec temporaires
partagés a terminé 3 examens sur 28 à 60 s. Dans la comparaison suivante à
120 s, la fusion d’`AndExists` a débloqué la quasi-vivacité de
CircularTrains-096 en 98,6 s. SquareGrid-040204 termine avec les deux versions
autour de 71 s, et la variante fusionnée réduit son pic mémoire de 16 %.
[Pilote Table](runs/table-pilot-shared-v1/summary.json) · [Comparaison AndExists](runs/table-fused-and-exists-v1/summary.json)

La [campagne à masque fixe](runs/nupn-fixed-mask-campaign-v1/summary.json)
ajoute six comptes validés sur douze modèles P/T de onze familles. Elle utilise
deux essais simultanés, avec 15 min et 16 Gio sans swap par modèle.
Solitaire-SqrNC5x5, Anderson-06 et UtahNoC étaient des échecs antérieurs.
FireWire-11, FlexibleBarrier-04b et MedleyA-17 étaient inédits en `StateSpace`
dans l’historique utilisé pour sélectionner le panel. Les deux témoins
HealthRecord terminent en 33,3 s pour le 15 et 764,4 s pour le 16. Les quatre
timeouts sont ErlangenMainframeV2-bP05C05, ShieldRVt-004B, DiscoveryGPU-14b et
NoC3x3-1A. Leurs derniers points de contrôle sont en exploration.
[Plan et références exactes](runs/nupn-fixed-mask-campaign-v1/plan.json)

`--event-groups` règle l’organisation des événements pendant l’exploration.
La fusion des relations avant le calcul d’image se règle avec
`--relation groups-same-write`, `--relation groups` ou
`--relation groups-fixed-mask`. Ces modes de fusion sont actuellement
disponibles avec NUPN et BFS. [Compilation des groupes](../lib_mcc/symbolic.ml)

### Campagnes mesurées

Chaque ligne décrit le binaire et le panel de l’essai à cette date.
Les diagnostics et les reprises ciblées documentés plus bas montrent
l’effet des changements depuis ces campagnes. Les taux du tableau
restent des points de comparaison historiques.

| Campagne | Périmètre | Durée | Essais et résultats |
|---|---|---:|---|
| [`pilot-2026-v4`](analysis/pilot-2026-v4/report.json) | StateSpace et ReachabilityDeadlock | 8 h | 3 626 essais : 1 708 `SOLVED`, 1 054 `BOUND_EXCEEDED`, 733 `TIMEOUT`, 131 `UNSUPPORTED`. 153 couples distincts résolus. |
| `pilot-2026-v8` | StateSpace et ReachabilityDeadlock | 12 h | 4 130 essais : 1 843 `SOLVED`, 875 `BOUND_EXCEEDED`, 1 184 `TIMEOUT`, 228 `UNSUPPORTED`. 168 couples résolus sur 237 modèles. 103 comparaisons à des références, aucun désaccord. |
| `pilot-2026-other-exams-v1` | 11 examens sur les modèles P/T | 24 h | 6 348 essais : 946 `SOLVED`, 1 276 `BOUND_EXCEEDED`, 2 520 `TIMEOUT`, 1 595 `UNSUPPORTED`, 11 `OUT_OF_MEMORY`. 578 modèles visités. |
| `pilot-2026-bound-adaptive-v1` | 11 examens sur les 116 modèles précédemment en dépassement de borne | 24 h | 3 246 essais : 474 `SOLVED`, 2 673 `TIMEOUT`, 99 `UNSUPPORTED`. 190 couples modèle/examen distincts résolus. |
| [`recovery-2026-9h-v1`](runs/recovery-2026-9h-v1/summary.json) | Anciens échecs et couples P/T inédits | 9 h | 393 essais, 157 `SOLVED` dont 99 anciens échecs et 58 cas inédits, 231 `TIMEOUT`, 5 `OUT_OF_MEMORY`. Les 16 résultats disposant d’une référence concordent avec elle. |
| [`nupn-fixed-mask-campaign-v1`](runs/nupn-fixed-mask-campaign-v1/summary.json) | `StateSpace` sur 12 modèles NUPN | 44 min | 8 `SOLVED` dont 6 nouveaux comptes, 4 `TIMEOUT`. Huit comptes exacts validés contre tedd. |
| [`autostrat-2026-16h-v1`](runs/autostrat-2026-16h-v1/summary.json) | `--auto-strat` sur les 13 examens, en P/T et en coloré | 16 h | 715 essais sur 289 modèles de 147 familles. 199 `SOLVED` (27,8 %), 420 `TIMEOUT`, 96 `OUT_OF_MEMORY`. Les 22 résultats comparés concordent avec leur référence. |

Les campagnes et leurs essais sont conservés dans `data_mcc/runs/<campagne>/`.
Les nombres d’essais réussis ne sont pas des nombres de couples distincts :
plusieurs configurations peuvent résoudre le même couple.

### Campagne de 16 h sur le choix automatique

`autostrat-2026-16h-v1` a exécuté uniquement `--auto-strat`, une fois par
couple modèle/examen. La file couvre les 13 examens, les modèles P/T et
colorés du corpus 2026 et ses 147 familles. Les 26 premières entrées
couvrent chaque combinaison d’examen et de type de modèle. La suite
alterne les examens avec environ trois essais P/T par essai coloré et
répartit les tailles dans chaque famille. Le rapport distingue les
essais terminés de l’ensemble des 25 389 couples planifiés.

Le budget mural est de 16 h, avec un maximum de 240 s par essai,
deux essais simultanés, quatre workers par essai et un cgroup v2
de 16 Gio par essai sous un plafond commun de 28 Gio, sans swap.
Le binaire, les scripts exécutés et les registres de catalogue, de
références et de convertisseurs sont conservés avec le plan. Chaque
essai enregistre le profil réellement appliqué, le motif, les options,
le moteur, le nombre de variables et les choix successifs après
extension de bornes. Un essai qui s’arrête avant tout choix a une
valeur vide. Les verdicts sont comparés aux références enregistrées
quand elles existent. Ces mesures locales servent à évaluer le sélecteur.
[Plan de campagne](runs/autostrat-2026-16h-v1/plan.json) · [Rapport final](runs/autostrat-2026-16h-v1/summary.json)

| Dernier choix enregistré | Résolus | Essais |
|---|---:|---:|
| BFS local binaire standard | 176 | 398 |
| BFS binaire avec bits entrelacés | 11 | 108 |
| Chaining après extension des bornes | 9 | 50 |
| Chaining avec bits entrelacés | 0 | 5 |
| NUPN/FORCE à masque fixe | 3 | 6 |
| Aucun choix enregistré | 0 | 148 |

Le panel a résolu 149 essais P/T sur 530 et 50 essais colorés sur 185.
Les profils ont été appliqués à des cas différents. Leurs taux de
réussite décrivent le panel tel qu’il a été exécuté.

Le dernier checkpoint situe 266 des 420 timeouts en exploration.
Table était le dernier moteur choisi dans 138 essais, dont 104 timeouts
en exploration. Les 199 succès utilisaient C68MT. Parmi les 96 échecs
mémoire, **82 sont survenus avant l’enregistrement d’un profil**.
Le dernier checkpoint indique la réduction pour 42 et `parse` pour 40.
Cette dernière phase peut inclure la conversion des modèles colorés.
Les 66 autres essais sans profil ont expiré.

Pour comparer le choix d’un binaire ultérieur sur les cas déjà réussis,
rejouer uniquement le planificateur, en lui redonnant les bornes
successives qui avaient déclenché les reprises.

```sh
python3 analysis_mcc/run_auto_strategy_campaign.py \
  --binary _build/default/bin/mcc.exe \
  --replay data_mcc/runs/autostrat-2026-16h-v1/summary.json \
  --output data_mcc/runs/autostrat-2026-16h-v1/profile-comparison.json
```

`SAME_PROFILE` signifie que les options de résolution et le moteur
sont identiques à chaque tentative. Les nombres de variables restent
consultables dans les deux traces. La comparaison ne recalcule aucun
état ou verdict, et ne mesure pas le temps de résolution.

### Effet mesuré des bornes adaptatives

La comparaison appariée porte sur les 1 276 couples qui avaient tous terminé en
`BOUND_EXCEEDED` avec le profil de base de `pilot-2026-other-exams-v1`. Dans la
nouvelle campagne, le même profil en a résolu **174** ; 1 058 ont expiré et 44
ont atteint la limite de variables. Aucun de ces essais n’a terminé avec le
statut `BOUND_EXCEEDED` : l’agrandissement permet de poursuivre jusqu’à une
solution exacte, une autre limite ou un timeout.

Sur la campagne adaptative complète, **474 essais réussis** correspondent à
**190 couples distincts** et 4 464 verdicts de propriétés. Aucun de ces 474
résultats n’a été comparé à une référence officielle disponible dans le registre
au moment de l’exécution ; aucun désaccord entre profils n’a été détecté. Ils ne
doivent donc pas être présentés comme 474 résultats validés officiellement.

La campagne a essayé trois moteurs sur ce périmètre : BFS frontier (1 276
essais), chaining (1 276) et delta worklist (694). Chaining résout 186 couples,
contre 174 pour BFS frontier : il résout 16 couples où BFS expire, tandis que
BFS en résout 4 où chaining expire. Delta worklist ne résout aucun couple
supplémentaire par rapport à BFS dans cet essai. Les fermetures `block-closure`
et `hierarchical-closure`, BFS reached, les relations globales/partitionnées et
les autres ordres n’ont pas été atteints dans cette campagne ciblée. Ces
comparaisons n’ont qu’un essai par configuration.

Les **2 673 timeouts** dominent les échecs. Le dernier checkpoint persisté
indique `solve` pour 2 322, `properties` pour 261, `prepare` pour 89 et
`count_exact` pour un essai ; ces checkpoints localisent la dernière phase
annoncée, pas le temps exact passé dans cette phase. Les essais réussis ont
consommé environ 1 895 secondes en évaluation des propriétés, 1 507 en
préparation et 615 en résolution. Le pic mémoire cgroup est de **4,18 Gio sur
16 Gio**, sans OOM. Les 99 `UNSUPPORTED` concernent neuf modèles qui demandent
257 à 259 variables, juste au-dessus de la limite C68MT.

Les campagnes v4, v8 et autres examens ont utilisé des versions ou des grilles
différentes. Leurs nombres ne peuvent pas être additionnés pour annoncer un
score global. Le sweep adaptatif ciblait 116 modèles P/T. L’adaptateur BenchKit a été testé
localement, mais le kit officiel n’a pas été exécuté en VM et aucune soumission
au concours n’a eu lieu. Les métriques secondaires StateSpace non calculées
sont transmises comme `-1`. **Nous n’avons donc pas de score MCC global fiable
et ne pouvons pas encore qualifier le moteur de compétitif au classement.**

Des validations fonctionnelles antérieures ont comparé 103 essais de `v8` à des
références sans désaccord, ainsi que 20 verdicts sur cinq familles colorées et
39 couples P/T. Ces contrôles concernaient leurs versions respectives ; ils ne
remplacent pas la vérification des nouveaux résultats adaptatifs.

## Méthodes qui ont résolu des cas

Les blocs d’options ci-dessous utilisent la syntaxe actuelle. Les durées
correspondent aux budgets et binaires des essais cités. Pour reproduire
exactement un résultat historique, utiliser le binaire archivé et la
commande du `result.json` local. Pour comparer avec le moteur actuel,
reprendre le même modèle, le même examen, le même budget et la même
isolation, avec les options actuelles.

### Encodage binaire réduit, temporaires partagés et BFS local

```text
--encoding binary --bound auto --reduction structural
--strategy bfs-frontier --relation local --transition-repr auto --temporaries shared
--order transition-interleaved --event-order pnml --event-groups size --group 8 --workers 4 --memory 16GiB
```

C’est la configuration actuelle correspondant au profil qui avait fourni
153 succès sur les 333 essais C68MT de la campagne de rattrapage. Ces mesures
utilisaient l’ancien ordre PNML et ne valident pas encore l’ordre combiné.
Par exemple, TwoPhaseLocking-nC00010vN terminait
`StateSpace` en 0,19 s et Parking-208 résout `ReachabilityDeadlock` en 8,29 s.
Le budget par essai figure dans le rapport. [Campagne de rattrapage](runs/recovery-2026-9h-v1/summary.json)

Le moteur prouve des constantes et des invariants linéaires à partir du
marquage initial et des variations de jetons. Il remplace les places
éliminées par des expressions sur les places stockées. Il compacte aussi
les groupes mutuellement exclusifs et code un compteur par son quotient
quand ses variations préservent un reste constant. Le choix des pivots
peut garder une place dont la reconstruction rendrait une garde coûteuse,
à taille ROBDD au plus égale.

Chaque champ dont la valeur finale est déterminée utilise une
affectation directe, y compris dans une transition qui modifie aussi
des compteurs par une relation. Le cadre local réserve des bits
temporaires aux seuls champs dont la valeur finale dépend de
l’ancienne. Les cadres partagent les mêmes emplacements de travail
entre transitions quand le layout le permet.
Pour chaque tour de BFS, le moteur calcule les successeurs de la frontière,
réunit ces images et retire les états déjà atteints. La frontière vide
établit le point fixe, puis `StateSpace` compte les affectations exactement.
[Réduction et cadres](../lib_mcc/layout.ml) · [Images et parcours](../lib_mcc/symbolic.ml)

### Repli Table au-delà de 65 536 variables

Le solveur utilise Table automatiquement si le profil requiert plus de
65 536 variables après réduction et disposition des temporaires.
Les deux moteurs appliquent le même réducteur structurel. Lors d’une
image, Table calcule `∃x (S(x) ∧ R(x,y))` par une
récursion fusionnée qui choisit entre construire le nœud courant et réunir
ses deux branches si la variable est quantifiée. Cela évite de matérialiser
la conjonction complète avant la projection.

La campagne de rattrapage a obtenu quatre succès sur 60 essais Table,
dont JoinFreeModules-0050 en 39,36 s. Dans la comparaison appariée à
120 s, la fusion a débloqué `QuasiLiveness` sur CircularTrains-096 en
98,6 s. SquareGrid-040204 réussit avec les deux versions et utilise 16 %
de mémoire en moins dans la version fusionnée.
[Comparaison Table](runs/table-fused-and-exists-v1/summary.json) · [Implémentation](../lib/robdd/table.ml)

### Caches et pression mémoire de Table

La table d’unicité partage les nœuds par références faibles. Les caches
persistants d’AND, `andExists` et `andExistsFlip` utilisent des clés
numériques qui encodent les racines, leur polarité et, selon la
primitive, l’ensemble quantifié et les renommages. Une entrée devient
admissible après une réutilisation dans l’opération. Le résultat est
stocké par référence faible et reste réutilisable entre les appels du
même gestionnaire tant qu’il est vivant. Un hit dans la génération
précédente est promu dans la génération courante. Chaque génération
contient au plus 32 768 entrées par primitive. OR conserve son cache
faible à deux générations et sa politique d’insertion directe.

`count` garde un entier par nœud vivant pour la dernière liste de variables
triée et compte directement les bits vrais des feuilles compactes.
`count_nodes` marque les identifiants des nœuds dans un bitmap à pages
allouées à la demande. Ce bitmap devient collectable après chaque appel.

Les mémos locaux retiennent leurs résultats pendant l’opération. Le
plafond partagé de 500 000 entrées couvre notamment la projection, les
calculs booléens qu’elle appelle et le renommage en cas de repli.
Une rotation transfère les entrées réutilisées au cache faible et vide
les mémos. À la fin de l’appel, les mémos locaux deviennent
collectables. Les parcours Table vérifient périodiquement le délai
MCC. À partir de 65 % du budget mémoire en taille de tas échantillonnée,
Table vide les mémos actifs concernés et déclenche une collection
majeure. Si le tas vivant dépasse encore 85 % du budget après la
collection, le solveur renvoie `OUT_OF_MEMORY`.

| Champ | Mesure |
|---|---|
| `table_stats.operations` | `local_hits`, `current_hits`, `previous_hits`, `misses`, `admissions` et `promotions` par primitive. |
| `rotations`, `memo_rotations`, `max_memo_entries` | Rotations des générations, vidages des mémos et maximum des entrées locales simultanées. |
| `table_stats.memory` | Budget, contrôles, collections forcées, temps de GC, pic de tas échantillonné et pic vivant observé après GC forcé. |
| `decision_nodes_created` | Nœuds de décision créés depuis l’initialisation du gestionnaire. Pour la taille finale du diagramme coloré atteint, lire `nodes` dans le résultat. |

[Implémentation Table](../lib/robdd/table.ml) · [Collecte des résultats](../scripts/mcc_bench_worker.py)

### NUPN certifié, ordre FORCE et groupes à masque fixe

```text
--exam StateSpace --encoding nupn --bound auto
--strategy bfs-frontier --order force --relation groups-fixed-mask
--relation-group-divisor 4 --group 8 --workers 4 --memory 16GiB --timeout 900
```

Ce profil a fourni huit comptes vérifiés contre tedd sur douze modèles,
dont six nouveaux pour le panel. HealthRecord-16 termine en 764,4 s
avec 1 989 873 167 440 états. Le profil a aussi débloqué Anderson-06 en
41,2 s, UtahNoC en 69,8 s et Solitaire-SqrNC5x5 en 300,9 s.
[Campagne et comptes exacts](runs/nupn-fixed-mask-campaign-v1/summary.json)

Le moteur vérifie l’exclusivité de chaque unité NUPN et représente ses
places par un code unique, avec un code pour l’unité vide. FORCE déplace
chaque unité vers la moyenne des centres des transitions qui l’utilisent.
Il accepte une nouvelle permutation quand la somme des étendues des
transitions diminue.

Le regroupement commence par les écritures identiques. Il prend ensuite
le groupe de plus petit support et cherche celui qui lui ajoute le moins
de variables. Il fusionne si le support de l’union tient dans `N/4`,
où `N` est le nombre de variables d’état. Chaque alternative garde
inchangées les variables supplémentaires de son cadre. Le mode à masque
fixe complète chaque groupe au cadre d’écriture commun, de façon à
réutiliser le même masque de quantification pour tous les appels à
`AndExists`. Les relations restent distinctes. À chaque tour, le moteur
réunit leurs images et les renomme une fois après l’union.
[Ordre FORCE](../lib_mcc/nupn.ml) · [Fusion des relations](../lib_mcc/symbolic.ml#L741)

### Chaining, bornes adaptatives et relation globale

Pour **chaining**, reprendre le profil binaire avec
`--strategy chaining --relation local --temporaries auto --timeout 30`.
Un balayage applique chaque transition à l’ensemble atteint enrichi par
les transitions précédentes. Les états ajoutés peuvent ainsi servir dans
le même tour. Les balayages s’arrêtent quand un tour complet n’ajoute
aucun état. Avec `--bound auto`, un témoin de débordement sur une place
non certifiée agrandit son domaine et le solveur relance l’essai avec
les nouvelles bornes. Sur le panel apparié des anciens dépassements de
borne, chaining résout 186 couples modèle/examen, contre 174 pour BFS,
avec 16 succès propres à chaining et quatre propres à BFS.
[Exemple StableMarking](runs/pilot-2026-bound-adaptive-v1/trial-ad138cfb8d6bba52162b0507/result.json) · [Boucle d’adaptation](../lib_mcc/solver.ml)

Avec les relations locales, `chaining` vérifie toutes les transitions
sur le marquage initial. Après chaque image, il vérifie les successeurs
contre les seuls prédicats de débordement qui lisent au moins un bit
modifié par le tir. Le support inclut les bits utilisés pour les places
reconstruites. Le profil enregistre le nombre d’intersections réellement
calculées dans `overflow_predicates`.
[Vérifications de débordement](../lib_mcc/symbolic.ml)

Le profil historique **BFS sur l’atteint avec une relation globale**
utilisait l’ordre PNML, avec `--strategy bfs-reached --relation global
--encoding binary --event-order pnml --event-groups support --group 8
--transition-repr auto --batch-limit 64 --workers 4 --timeout 30
--memory 16GiB`, C68MT et les bornes automatiques. Pour le rejouer avec le
moteur actuel, utiliser `--order transition-interleaved`. Le moteur
complète chaque transition par les égalités courant–suivant des places
inchangées et prend la disjonction des relations. Une seule image par
tour s’applique alors à l’ensemble atteint. Ce profil termine
CircadianClock-000100 en 3,15 s et FireWire-01 en 8,28 s dans le pilote
historique. Sur CSRepetitions-03, c’est la variante `bfs-frontier` avec
la même relation globale qui termine, en 25,30 s.
[Pilote des stratégies](runs/solve-strategies-v7/observations.json) · [Options du pilote](../analysis_mcc/benchmark_solve_strategies.py)

### Entrelacement des bits pour les gardes affines

L’ordre actuel `transition-interleaved` rapproche d’abord les groupes qui
coapparaissent dans les supports de transition, puis entrelace leurs bits.
Les mesures ci-dessous comparent les anciens ordres PNML et bit-interleaved ;
elles ne mesurent pas encore ce nouvel ordre. Les deux essais utilisent `--exam StateSpace
--timeout 120 --memory 16GiB`, le moteur Table et un cgroup par modèle. Le mode
entrelacé visite les bits de même poids de tous les champs avant de
passer au poids inférieur. Dans chaque cadre de transition, les bits
temporaires sont accolés aux bits d’état qu’ils copient. Les pivots et
le nombre de variables sont identiques pour les deux ordres.

La compilation affine parcourt les bits dans l’ordre des variables.
Elle mémorise les seuils restants, utilise la somme maximale des poids
restants pour élaguer les cas triviaux et leur PGCD pour réunir des
seuils équivalents. Entrelacer les poids change les sommes partielles
que cette récursion doit distinguer. Les deux modèles passent la
préparation avec l’ordre entrelacé et expirent pendant l’exploration.

| Modèle | Variables | Événements terminés avec PNML | Événements terminés avec entrelacement | Dernier tour annoncé |
|---|---:|---:|---:|---:|
| CloudOpsManagement-20480by10240 | 288 | 0 | 29 en 0,37 s | 16 |
| CircularTrains-192 | 863 | 165 | 192 en 59,25 s | 3 |

[Témoin PNML](runs/guard-aware-pivots-v1/summary.json) · [Essai entrelacé](runs/bit-interleaved-120s-v1/summary.json)

### Préparation creuse sous 16 Gio

Les deux reprises ont conservé les examens, les options `--auto-strat`
et les limites de la campagne d’origine. Les anciens essais atteignaient
tous deux le plafond mémoire avant le choix du profil. Les nouveaux
atteignent l’exploration avec Table, puis expirent à 240 s.

| Modèle et examen | Dernière phase de l’ancien essai | Pic mémoire du nouvel essai | Dernier tour annoncé |
|---|---|---:|---:|
| Philosophers-10000, `OneSafe` | Lecture PNML | 0,50 Gio | 1 |
| BART-060, `ReachabilityCardinality` | Réduction | 5,17 Gio | 4 |

En rejouant seulement la lecture et le choix du profil, Philosophers
demande 6,0 s et 228 Mio de RSS, BART 2,9 s et 109 Mio. Ces mesures
s’arrêtent avant la construction des ROBDD et l’exploration.
[Comparaison à 240 s](runs/sparse-preparation-240s-v2/summary.json)

### Lecture PNML en flux

Le moteur traite chaque élément PNML à sa fermeture. Les arcs dont les
extrémités sont déjà connues alimentent directement les listes
d’incidence. Les autres sont résolus après lecture, y compris ceux qui
passent par des références de page. L’importeur coloré vérifie les
identifiants du P/T déplié en écartant les sous-arbres d’arcs au fil de
la lecture. Le fichier temporaire est écrit à côté du rapport, sur le
même système de fichiers que les artefacts.

`DLCshifumi-PT-6b` en `UpperBounds` atteignait 16 Gio à la lecture
PNML dans la campagne de 16 h. La reprise avec `--auto-strat` atteint
l’exploration et expire à 240 s avec un pic de **0,59 Gio**.
[Reprise de DLCshifumi](runs/pt-memory-control-v1/result.json)

Sur `GlobalResAllocation-COL-11` en `LTLCardinality`, le dépliage
produit environ 2,7 millions de transitions et 25,5 millions d’arcs.
Dans la reprise d’une heure, l’essai atteignait le plafond de 16 Gio
après 173 s, avant le choix du profil. Deux diagnostics à 650 s ont
franchi la validation des identifiants. Le pic passe de **14,17 Gio**
avec l’ancien parseur P/T à **6,22 Gio** avec la lecture XML en flux.
Les deux essais expirent pendant le chargement du P/T.
[Ancien chargement](runs/colored-memory-recheck-v1/result.json) · [Chargement en flux](runs/colored-memory-streaming-v1/result.json)

Avec l’indexation directe des arcs, la reprise du P/T déjà déplié
entre en réduction après **339,5 s**. Elle expire à 360 s avec un pic
de **7,51 Gio**. Ce diagnostic mesure le chargement et le début de la
réduction sous le plafond de 16 Gio.
[Reprise du P/T déplié](runs/pt-memory-expanded-v1/result.json)

### Invariants locaux et preuve directe de OneSafe

La recherche de groupes commence par les places marquées et saute les
points de départ déjà couverts par un groupe certifié d’au plus un
jeton. Le budget dépend du nombre de variations non nulles et décompte
les parcours d’arcs. Le réducteur vérifie la borne sur le réseau avant
de la retenir.

Pour un examen `OneSafe` sur le réseau P/T, si une borne d’au plus un
jeton est certifiée pour chaque place, le moteur répond pendant la
préparation. Le résultat indique `proof.kind = certified_place_bounds`,
`reachability_complete = false` et ne fournit pas de comptes d’états ou
de blocages. `--diagnostics true` demande toujours l’exploration.

Le solveur cherche aussi directement si deux jetons sont atteignables
sur les places encore ouvertes, ou si les préconditions de chaque
transition sont atteignables pour `QuasiLiveness`. Une fermeture arrière
complète peut prouver l’impossibilité. Un chemin est rejoué avant
d’établir qu’un objectif est atteignable. Si `OneSafe` passe par
l’exploration symbolique, le solveur teste directement les places
encore ouvertes sur l’ensemble des marquages atteignables.

Avec `--bound auto`, une place qui contient déjà plus d’un jeton au
marquage initial suffit à conclure `OneSafe = false`. Pour un réseau
coloré, les jetons de toutes les couleurs d’une même place sont
additionnés. Le résultat `initial_unsafe_marking` indique la place et
son nombre de jetons.

Philosophers-10000 passe d’un timeout à 240 s à `OneSafe = true` en
**6,23 s** avec un pic cgroup de **252 Mio**. Les **50 000 places** sont
couvertes par les bornes certifiées. Le solveur n’a construit aucun ROBDD.
[Reprise à 240 s et 16 Gio](runs/local-invariants-240s-v1/summary.json)

### Fusion des affectations directes

Pour le calcul des successeurs, le moteur regroupe les affectations
directes qui écrivent les mêmes bits avec les mêmes valeurs. Il réunit
les conditions de tir, contrôles de débordement inclus, par un `OU`.
La projection existentielle sur les bits écrits se distribue sur ce
`OU`. Chaque groupe peut donc calculer une seule image, puis fixer les
valeurs écrites. Les propriétés qui nomment des transitions, les
préimages et les témoins de débordement utilisent les événements
individuels. Le JSON indique le nombre d’événements avant et après
fusion dans `assignment_fusion`.

Sur le témoin BART-002, les deux versions trouvent exactement les mêmes
17 424 états, le même nombre de blocages et les mêmes 16 verdicts
`ReachabilityFireability`. La fusion ramène les images par tour de
404 à 264.

Sur BART-060, l’essai `ReachabilityCardinality` à 240 s et 16 Gio
passe de 12 120 à 7 920 images par tour. Le quatrième tour est annoncé
à 73,2 s après fusion, contre 88,6 s avant. Les deux essais expirent
en exploration, avec des pics mémoire de 6,02 et 6,16 Gio.
[Comparaison sur BART-060](runs/assignment-fusion-240s-v1/summary.json)

### Sommes de jetons et groupes exclusifs certifiés

Pour les comparaisons linéaires, le compilateur de propriétés ramène
les deux membres à une seule expression. Il annule les termes communs,
intègre les places constantes et rassemble les coefficients par groupe
exclusif. Un groupe exact couvert avec le même coefficient sur chaque
place contribue une constante. Pour un groupe partiellement couvert,
la valeur dépend seulement de la place sélectionnée par son code, avec
une contribution nulle quand aucune place de la somme est active. Le
compilateur construit les bits des contributions restantes avant de les
additionner. Les références répétées à une place conservent leur
multiplicité.

Sur BART-060, `ReachabilityCardinality` termine en **64,1 s**
avec un pic de **2,75 Gio** et rend les 16 verdicts. Le profil est
`--relation local --strategy block-closure --event-groups component --group 256`.
Le délai est de 240 s et la limite mémoire de 16 Gio, comme dans le
témoin qui expirait pendant les propriétés. L’évaluation des propriétés
prend **2,12 s** sur la nouvelle version. Le compte exact des états
concorde avec le produit indépendant de 60 composants de 132 états.
[Essai avec simplification](runs/bart-certified-sums-240s-v1/summary.json) · [Témoin à 240 s](runs/bart-component-closure-240s-v1/summary.json)

### Maximum symbolique pour UpperBounds

Pour une requête sur une seule place, le solveur réutilise la borne
certifiée par les réductions générales quand elle existe. Sinon, il
cherche une somme non croissante contenant la place demandée et dont
la valeur initiale vaut zéro ou un. Il construit le groupe à partir de
cette place et vérifie que chaque tir préserve ou diminue la somme.
Le plafond de 64 places de la recherche générale ne s’applique pas à
cette recherche ciblée.

Avant de compiler le ROBDD, le solveur teste si la place peut atteindre
un seuil. Il part de la quantité demandée, remonte les transitions
productrices et calcule les prérequis nécessaires pour tirer. Il écarte
les demandes déjà couvertes par une demande moins exigeante ou exclues
par une borne certifiée. Les requêtes partagent les préconditions déjà
calculées et les demandes dont l’impossibilité a été prouvée. Le solveur
rejoue chaque chemin trouvé sur le réseau d’origine. Lorsque la fermeture
arrière est complète et ne contient pas le marquage initial, il peut
abaisser la borne et chercher le maximum sous ce seuil.

Sans borne certifiée, il teste le marquage initial plus un jeton, puis,
si un témoin existe, un jeton de plus que la valeur atteinte. Un budget
épuisé laisse la question ouverte pour le calcul symbolique. Le suivi
`upper_bounds` indique les bornes certifiées dans `certified_bounds`,
les seuils impossibles dans `unreachable_thresholds` et le nombre de
maxima prouvés dans `proved_queries`.

Le moteur compile chaque somme avec le même traitement des constantes
et des groupes exclusifs que pour les comparaisons linéaires. Il utilise
le ROBDD des états atteignables produit par la stratégie sélectionnée,
y compris avec `--auto-strat`. Du bit de poids fort au bit de poids faible,
il garde un `1` dès qu’un état compatible avec le préfixe retenu peut
le réaliser. Une somme constante se lit directement. Ce parcours donne
un maximum exact, avec les références répétées et les sommes sur
plusieurs places.

À commandes identiques et sous 240 s et 16 Gio, les deux anciens
timeouts de `UpperBounds` terminent avec les 16 maxima attendus.
ResAllocation-R003C010 prend **0,53 s**, dont **9 ms** dans les
propriétés. CO4-04 prend **2,05 s**, dont **7 ms** dans les propriétés.
[Comparaison avant et après](runs/upperbounds-symbolic-240s-v1/summary.json)

Avec `--auto-strat`, BART-060 sélectionne la fermeture par composantes
et Table. `UpperBounds` termine en **61,0 s**, dont **0,11 s** dans
les propriétés. Les 16 maxima, y compris les sommes sur plusieurs
composants, concordent avec une énumération indépendante par composante.
[Validation sur BART-060](runs/bart-upperbounds-auto-240s-v1/summary.json)

### Choix automatique de la fermeture par composantes

Le sélecteur relie les champs stockés que chaque transition utilise
ensemble. Il inclut les entrées des reconstructions affines dont les
gardes et les contrôles de débordement dépendent. Les événements sans
écriture gardent leur support lors du regroupement. Le choix apparaît
dans le JSON sous le motif `independent_components`.

Sur BART-060, `--auto-strat` choisit 60 blocs et termine
`ReachabilityCardinality` en **63,4 s**. L’ancien sélecteur choisit le
BFS local et expire à 240 s. Les 16 verdicts concordent avec le profil
manuel et le compte d’états avec le produit indépendant. BART-002 et
deux réseaux synthétiques d’anneaux indépendants conservent leurs
résultats exacts en passant à la fermeture par composantes. Les témoins
Philosophers-5 et NQueens-05 gardent le BFS et reproduisent leurs comptes.
[Comparaison appariée](runs/auto-components-240s-v1/summary.json)

### Les 13 timeouts en exploration de la reprise d’une heure

Le rapport de la reprise d’une heure contient 13 expirations dont le
dernier checkpoint était l’exploration. Le diagnostic les rejoue avec
`--auto-strat`, 900 s et 16 Gio par essai. Le fichier
`bfs-profile.json` sépare le coût des images locales, des unions, du
filtrage et des contrôles de débordement.
[Campagne de diagnostic](runs/exploration-retries-900s-v1/summary.json)

Une vérification bornée de `StableMarking` a trouvé, pour chaque place
du modèle d’origine, une séquence valide qui change son nombre de jetons.
La profondeur maximale des témoins est de 1 pour PGCD, 2 pour
Philosophers et 5 pour TwoPhaseLocking. Sur les réseaux colorés, la
vérification compare la somme sur toutes les instances P/T de chaque
place d’origine. Cela établit `false` sur les trois cas.
[Séquences de tir](runs/exploration-retries-900s-v1/stable-marking-witnesses.json)

Le moteur intègre désormais cette preuve avec `--auto-strat`. Après le
choix du profil et avant la compilation ROBDD, il choisit des transitions
selon leur effet sur les groupes de places, puis cherche des séquences
courtes en vérifiant exactement chaque tir. Il rend `false` dès qu’il
dispose d’un témoin pour chaque groupe. Si la recherche bornée est
inconclusive, le solveur poursuit l’exploration habituelle. Le mode
`--diagnostics true` conserve l’exploration complète.

Sous 240 s et 16 Gio, les trois reprises produisent le certificat
`stable_marking_witnesses`. TwoPhaseLocking termine en **0,07 s**,
PGCD en **1,07 s** et Philosophers-100000 en **129,4 s**, dont **0,64 s**
pour la recherche de témoins et **111,7 s** pour l’import et la lecture.
[Reprises avec le moteur](runs/stable-marking-witnesses-240s-v1/summary.json)

### Produit de Büchi symbolique

Sur Solitaire en `LTLFireability`, l’ancien solveur terminait les 22 tours
symboliques en 168 s environ. Le profil cumulait 84 s d’images locales et
75 s d’unions. Le rejeu expirait à 900 s pendant la construction du
graphe explicite, avant le produit avec l’automate LTL.
[Profil historique de Solitaire](runs/exploration-retries-900s-v1/trial-00001/bfs-profile.json)

Le produit de Büchi peut partir du domaine valide et explorer à la
volée lorsque toutes les places ont une borne ou un invariant
certifié. Dans les autres cas, il réutilise le ROBDD des marquages
atteignables. Chaque état de l’automate possède un ensemble de
marquages. Les prédécesseurs symboliques permettent de trouver ceux
depuis lesquels un cycle acceptant est accessible. Sur un réseau où
une somme pondérée non négative de jetons diminue strictement à chaque
tir, les cycles du produit sont cherchés aux blocages, puis le produit
remonte jusqu’au marquage initial. La vérification contrôle la
décroissance sur toutes les transitions avant d’utiliser ce raccourci.
Sur les petits réseaux où cette décroissance est établie, quelques
exécutions concrètes peuvent fournir un contre-exemple. En l’absence
de témoin, le calcul symbolique tranche la formule.

Pour chaque verdict LTL faux, `ltl.counterexamples` fournit la
séquence des tirs, les états traversés de l’automate et `loop_start`.
Un tir `null` répète un marquage bloqué. Le dernier pas revient au
couple marquage–automate situé à `loop_start`.

Solitaire en `LTLFireability` termine ses **16 formules en 147,7 s**
avec `--auto-strat` et un pic cgroup de **8,76 Gio**. La vérification
des formules prend **3,94 s**. Les 14 contre-exemples ont été rejoués
et les deux verdicts vrais vérifiés séparément.
[Résultat de Solitaire](runs/symbolic-ltl-solitaire-900s-v3/trial-00001/result.json) · [Vérification des verdicts](runs/symbolic-ltl-solitaire-900s-v3/verification.json)

Les neuf autres examens LTL qui expiraient pendant les propriétés dans
la campagne de 16 h ont été rejoués avec `--auto-strat`, 240 s et
16 Gio par essai. Cinq rendent leurs 16 verdicts, en plus de Solitaire
mesuré avec un plafond de 900 s. Les six réussites prennent toutes
moins de 240 s.

| Modèle | Examen | Temps total |
|---|---|---:|
| DLCround-PT-03a | LTLCardinality | 6,65 s |
| DiscoveryGPU-PT-06a | LTLCardinality | 19,75 s |
| AirplaneLD-PT-0200 | LTLCardinality | 41,50 s |
| FireWire-PT-01 | LTLFireability | 147,61 s |
| Eratosthenes-PT-100 | LTLCardinality | 165,61 s |

Les quatre expirations à 240 s surviennent dans le produit symbolique.
Aucun des neuf essais n’a atteint la limite mémoire.

| Modèle | Dernière formule atteinte | Temps écoulé au dernier relevé | Pic mémoire |
|---|---:|---:|---:|
| UtilityControlRoom-PT-Z2T3N10 | 00 | 184,50 s | 10,98 Gio |
| SwimmingPool-PT-10 | 00 | 132,80 s | 4,65 Gio |
| GPUForwardProgress-PT-40a | 03 | 239,42 s | 2,33 Gio |
| ResIsolation-PT-N08P1 | 06 | 228,05 s | 1,45 Gio |

Les 46 contre-exemples des cinq réussites ont été rejoués. Les
16 verdicts de FireWire concordent avec la référence disponible.
[Reprise des neuf cas](runs/symbolic-ltl-property-retries-240s-v1/summary.json) · [Vérification des témoins](runs/symbolic-ltl-property-retries-240s-v1/verified-witnesses.json)

Un état acceptant de Büchi dont les boucles couvrent tous les
marquages atteignables accepte toute continuation. Le moteur essaie
de l’atteindre par BFS dans le produit. Si tous les états acceptants
ont cette structure, l’accessibilité suffit pour le verdict. Sinon,
une tentative bornée précède le point fixe général. Un contre-exemple
conserve sa séquence de tirs et son cycle.

`MCC_PROFILE_LTL=1` enregistre les mesures par formule dans
`ltl-profile.json`, dont les atomes, les gardes de l’automate, les
images, les prédécesseurs et la reconstruction du témoin.
`MCC_LTL_ACCEPTING_SINK=0` permet de mesurer le point fixe général
sur la même entrée.

- SwimmingPool tranche la formule 00 en **0,11 s**, puis expire sur
  la formule 03 à 240 s. [Profil de SwimmingPool](runs/ltl-sink-shortcut-240s-v1/trial-00001/ltl-profile.json)
- ResIsolation expire dans le BFS sur l’examen complet à 240 s. Sur
  la formule 06 seule, la décision et le témoin prennent **4,59 s**
  avec le raccourci et **23,25 s** avec le point fixe. Les deux
  verdicts sont faux et les deux témoins ont été rejoués.
  [Comparaison sur ResIsolation](runs/resisolation-ltl-06-ab-v1/summary.json)
- GPUForwardProgress rend ses 16 verdicts en **491,63 s** sous
  le budget de 900 s. La formule 03 prend **7,69 s** et la 00
  **125,05 s**, dont **124,34 s** dans les prédécesseurs.
  [Profil de GPUForwardProgress](runs/ltl-product-profile-900s-v1/trial-00001/ltl-profile.json)
- UtilityControlRoom termine la formule 00 en **306,80 s**, dont
  **297,30 s** dans les prédécesseurs et **1,16 s** pour les atomes
  et les gardes de l’automate. Le raccourci a pris **5,92 s** dans
  les images avant le retour au point fixe général. L’essai expire à
  900 s sur la formule 01. À son dernier relevé, cette formule
  cumule **321,37 s** dans les prédécesseurs sur **327,73 s**.
  Le pic mémoire de l’essai est de **13,34 Gio**.
  [Profil d’UtilityControlRoom](runs/ltl-product-profile-900s-v1/trial-00002/ltl-profile.json)

Les prédécesseurs ont été comparés en plaçant la garde de Büchi
avant l’union des transitions, avec une variante qui partage le calcul
entre les étiquettes demandant le même ensemble cible. Les verdicts
concordent et les trois témoins d’UtilityControlRoom ont été rejoués.

| Formule isolée | Filtre après l’union | Filtre par étiquette | Filtre partagé par cible |
|---|---:|---:|---:|
| UtilityControlRoom 00 | 278,69 s · 34 appels | 338,74 s · 127 appels | 234,79 s · 34 appels |
| SwimmingPool 03 | 77,02 s · 1 055 appels | 288,72 s · 4 580 appels | 97,21 s · 1 055 appels |

Le calcul de référence est le filtre après l’union. Les variantes
locales s’activent avec `MCC_LTL_GUARDED_PRE=1` pour filtrer par
étiquette ou `MCC_LTL_GUARDED_PRE=shared` pour partager le calcul.
Les temps muraux proviennent d’essais qui se chevauchaient différemment.
[Essais appariés](runs/guarded-pre-and-live-roots-v1/ltl-summary.json) · [Vérification des témoins](runs/guarded-pre-and-live-roots-v1/verified-witnesses.json)

### Collecte des nœuds sur SatelliteMemory

Le profil des racines du BFS compte séparément les nœuds de
l’ensemble atteint et de la frontière. Au premier déclenchement
anticipé, à 122 s, leurs tailles sont de 34 417 et 26 031 nœuds.
La collecte ramène la table native de **35,90 millions à 54 385
nœuds** en **4,61 s**. La mémoire du cgroup passe de **4,52 à 2,29 Gio**.

Les deux essais instrumentés expirent à 900 s. Le profil de référence
atteint le tour 3 792 avec un pic de **14,18 Gio**. Avec la collecte
anticipée, le pic est de **7,19 Gio** au terme de l’essai et le dernier
relevé atteint le tour 4 544. Les neuf collectes anticipées cumulent
**41,56 s**. Le volume des racines explique une petite part de la table
avant collecte. Pour reproduire le profil, utiliser
`MCC_PROFILE_LIVE_ROOTS=1` et ajouter `MCC_C68MT_EARLY_GC=1` pour
l’essai de collecte à un tiers du budget natif.
[Profil de référence](runs/guarded-pre-and-live-roots-v1/satellite/bdd-roots-profile.json) · [Profil avec collecte anticipée](runs/guarded-pre-and-live-roots-v1/satellite-early/bdd-roots-profile.json)

Une reprise distingue l’effet du plafond natif et celui du GC OCaml.
Le cgroup reste limité à 16 Gio et le délai à 900 s. Les trois variantes
laissent C68MT déclencher ses collectes. Dans les variantes avec GC OCaml,
un relevé peut demander une collecte lorsque la mémoire native atteint
4 Gio. Sur l’un de ces relevés, le nombre de références OCaml passe de
711 à 151 en 0,16 s et la taille de la table native reste identique.

| Limite native | GC OCaml explicite | Résultat | Dernier tour annoncé | Pic cgroup |
|---|---|---|---:|---:|
| 8 Gio | Aucun | TIMEOUT | 4 416 | 8,58 Gio |
| 12 Gio | Périodique sous pression | OUT_OF_MEMORY à 850 s | 3 904 | 16 Gio |
| 8 Gio | Périodique sous pression | TIMEOUT | 4 432 | 8,80 Gio |

Les deux variantes à 8 Gio enregistrent quatre collectes natives.
Sur ce cas, la limite native de 8 Gio suffit à maintenir le processus
sous le plafond. Les variantes restent accessibles pour les diagnostics
avec `MCC_C68MT_NATIVE_LIMIT` et `MCC_C68MT_OCAML_GC=1`, en plus de
`MCC_PROFILE_LIVE_ROOTS=1` pour le relevé périodique.
[Comparaison du plafond natif et du GC OCaml](runs/satellite-native-budget-900s-v1/summary.json)

### Autres blocages observés dans les 13 reprises

Sur TwoPhaseLocking, le profil BFS à 300 s cumule environ 291 s dans
les images. À options identiques en passant à `chaining`, l’essai
expire aussi à 240 s. Sur Murphy, les cinq reprises de bornes ont
toutes eu lieu pendant la première seconde de l’essai précédent.
SatelliteMemory avait déjà subi un arrêt mémoire en exploration lors
de la campagne de 16 h.
[Essai chaining](runs/two-phase-chaining-240s-v1/result.json) · [Historique de Murphy](runs/autostrat-retries-1h-v1/trial-00020/bound-history.json) · [Arrêt mémoire de SatelliteMemory](runs/autostrat-2026-16h-v1/trial-00553/result.json)

### Écarter un blocage avec un invariant certifié

Pour `ReachabilityDeadlock`, une transition dont la garde dépend d'une
seule place après prise en compte des constantes donne, à tout blocage
éventuel, une borne supérieure sur cette place. Le solveur confronte ces
bornes aux équations de conservation. Une contradiction établit le
verdict `false` avant la compilation ROBDD. Si la preuve est
inconclusive, le BFS cherche les blocages accessibles.

Sur SatelliteMemory-PT-X65535Y2048, l'absence de tir de `t4` et de
`t9` imposerait `p11 = p5 = 0`, en contradiction avec `p5 + p11 = 1`.
Le verdict est obtenu en 16 ms dans le solveur, contre un timeout au rejeu
de 25 s. Le rapport contient l'équation et les transitions utilisées.
[Résultat](runs/certified-deadlock-cover-v1/result.json) · [Rejeu avant optimisation](runs/loop-refill-corpus-probe-v1/deadlock/result.json)

### Comptage combinatoire des anneaux à transferts de paires

Pour `StateSpace --auto-strat`, le moteur reconnaît, d'après les arcs,
un anneau orienté de blocs à trois places. Les deux transitions locales
font varier l'écart entre les compteurs, tandis que les transferts
déplacent une paire de jetons en préservant cet écart. La preuve exige
des totaux locaux initialement pairs ainsi qu'un marquage local
depuis lequel on peut équilibrer les deux compteurs. Elle vérifie aussi
l'ensemble des transitions et la connexion de l'anneau.

Dans un bloc, si les compteurs sont `a` et `b`, on note
`n = (a + b) / 2` et `h = a - n`. La somme `N` des `n` est conservée.
Un marquage accessible vérifie `n ≥ |h|` et la somme des parties
négatives de `h` est au plus `N - 2`. En effet, après un tir qui
augmente cette somme, le compteur `a` du bloc concerné vaut encore au
moins deux. Réciproquement, depuis l'équilibre `h = 0`, on fixe les
écarts négatifs en allouant d'abord deux paires de marge, puis les écarts
positifs. Les transferts dirigés redistribuent le surplus de paires à
écarts fixés.

Le calcul dénombre ces marquages par des sommes de coefficients
binomiaux. Un blocage exige `n = |h|` et `h ≤ 1` dans chaque bloc.
Les sommes utilisent les entiers exacts et parcourent les blocs.
Le compteur reste testé directement, y compris avec de grands entiers.
`StateSpace` choisit un profil fournissant les quatre métriques MCC ; il
n’impose plus la sélection du compteur combinatoire, limité aux états et
aux blocages. Les anciens rapports portent
`auto_strategy.reason = paired_transfer_ring` et le certificat des blocs et paires.

Sur PGCD-PT-D05N025, le lanceur obtient **1 585 536 525 017 640 états
et 1 245 836 blocages** en environ **35 ms**. Le modèle D02N005 concorde
avec l'exploration explicite.
[Résultat](runs/paired-transfer-ring-engine-v1/D05N025/result.json) · [Preuve de comptage](runs/pgcd-rotation-ab-v1/D05N025/full-rotation-900s/counting-proof.md)

### Quotient par compteurs pour la mémoire partagée colorée

Pour `LTLCardinality` et `ReachabilityCardinality`, l'importeur reconnaît un protocole de mémoire
partagée dont le bus autorise un seul accès externe à la fois. Il vérifie
les domaines, les marquages, les arcs et les gardes, indépendamment des
identifiants. Le quotient compte les processeurs ordinaires dans chaque
phase et distingue la phase du propriétaire de la mémoire empruntée.
Les pas et les sommes de jetons observées dans les propriétés sont
préservés. Le rapport identifie cette conversion par
`shared_memory_quotient`. Le modèle et les propriétés convertis servent
à relire les témoins et les statistiques du quotient. Les autres examens
et les réseaux dont la structure diffère suivent l'import habituel.

Sur SharedMemory-5, les 16 verdicts et les successeurs après projection
concordent avec le dépliage. Sur SharedMemory-100000, l'import intégré
atteint l'exploration et expire à 120 s avec un pic de 1,3 Gio.
[Validation du quotient](runs/colored-unfolder-memory-diagnosis-v1/summary.json) · [Essai du moteur](runs/shared-memory-quotient-engine-v1/summary.json)

### Transitions paramétrées pour les réseaux colorés

Avec `--auto-strat`, le moteur cherche une coordonnée de couleur qui
apparaît au plus une fois par type de tuple et que chaque transition
modifie avec une seule variable commune. Pour chaque couleur de cette
coordonnée, la projection abandonne les autres coordonnées et les
gardes. Elle couvre ainsi tous les tirs possibles. Si son exploration
prouve une capacité d’un jeton par case de tuple, et que cet encodage
réduit le nombre de cases, le moteur représente chaque case par une
valeur optionnelle. Les tirs joignent les jetons présents sur les
variables partagées, vérifient les gardes d’égalité ou d’inégalité et
énumèrent les couleurs des variables restantes à la demande.

Le rapport enregistre `auto_strategy.reason = parametric_colored_slots`.
Cette stratégie explore explicitement les marquages colorés avec
`StateSpace`, `ReachabilityCardinality`, `ReachabilityFireability`,
`CTLCardinality` et `CTLFireability`. L’import habituel prend le relais
pour les autres examens et les modèles sans certificat applicable.

Les 12 variantes de FamilyReunion sélectionnent cette stratégie. Sur
une variante aux domaines réduits, le dépliage confirme les 252
marquages, les 413 pas étiquetés, les 4 blocages et les 64 verdicts.
Sur la plus grande instance, les deux examens auparavant arrêtés
pendant le dépliage partagent un encodage à 540 045 cases optionnelles
pour 450 625 549 tuples possibles. Ils atteignent plus de 16 millions
de marquages au deuxième tour et expirent à 120 s sous une limite d’espace
d’adressage de 16 Gio, avec un pic RSS individuel inférieur à 10,5 Gio.
[Comparaison et mesures](runs/family-reunion-parametric-engine-v1/summary.json)

#### Symétrie des couleurs

Pour les examens de propriétés, `--auto-strat` choisit
`parametric_colored_symmetry` si un domaine utilisé contient au moins
deux couleurs interchangeables. Le fragment compilé n’observe que
l’égalité des couleurs et ses marquages initiaux sont uniformes ou
vides. Toute permutation interne à un domaine qui fixe les constantes
des gardes et des arcs préserve donc les tirs étiquetés et les sommes de
jetons par place.

Pendant un tir, le moteur essaie les couleurs présentes dans les écarts
au marquage initial et celles déjà liées, ainsi qu’une couleur fraîche
parmi les autres. Dans le domaine qui indexe les cases, deux couleurs
actives sont interchangeables si elles ont les mêmes occurrences, avec
les mêmes multiplicités et les mêmes autres coordonnées. Le moteur
garde chaque couleur déjà liée et essaie une seule des couleurs encore
libres de chaque classe. Après le tir, il renomme les couleurs domaine par
domaine selon leurs occurrences dans les places. Ce passage peut garder
plusieurs représentants d’une même orbite entre domaines. Chaque
renommage préserve les transitions franchissables et les verdicts CTL.
Le rapport donne le nombre de représentants dans `symmetry_states`.
`StateSpace` conserve l’exploration exacte sans quotient pour dénombrer
les marquages et les blocages du réseau d’origine.

Sur FamilyReunion aux domaines réduits, l’exploration passe de 252 à
127 marquages. Les 413 pas étiquetés concordent après projection et les
64 verdicts concordent avec le dépliage. Sur la plus grande instance,
les deux examens atteignent le 24ᵉ tour avec environ 530 000
représentants et un pic RSS inférieur à 1 Gio chacun. Ils expirent
encore à 120 s. Sans symétrie, ils étaient au deuxième tour et
utilisaient environ 10,4 Gio chacun sous la même limite d’espace
d’adressage de 16 Gio.
[Comparaison et mesures](runs/family-reunion-symmetry-v1/summary.json)

Le filtrage des couleurs actives conserve les 13 664 représentants,
les 41 623 pas étiquetés et les 32 verdicts du modèle réduit à deux
résidents. Sur le grand `CTLFireability`, il atteint environ 713 000
représentants contre 549 000 pour le témoin en 120 s sur le même cœur.
[Mesure du filtrage](runs/family-reunion-active-symmetry-v1/summary.json)

#### Recherche de témoins pour ReachabilityCardinality

Le moteur coloré sélectionne `parametric_colored_cardinality_witnesses`
avec `--auto-strat` quand toutes les formules sont des `EF` ou `AG`
sur des prédicats de cardinalité, éventuellement niés. Il évalue les
prédicats à la découverte de chaque marquage, avec les totaux de jetons
calculés une fois par place consultée. Un marquage qui satisfait la
cible établit un `EF` vrai. Un marquage qui viole la condition établit
un `AG` faux.

En préparation, le moteur calcule les invariants de conservation sur
les totaux de jetons par place. Il vérifie si la cible d’un `EF` ou le
contre-exemple d’un `AG` est compatible avec ces invariants, la
non-négativité des compteurs et les capacités déjà certifiées. Z3 charge
ces contraintes une fois et teste chaque cible en arithmétique
rationnelle. Seule une réponse `unsat` établit un verdict. Les prédicats
non linéaires sont relâchés pour ce calcul. Si Z3 est indisponible,
dépasse son budget ou laisse une cible indécise, la recherche de
témoins prend le relais. Le moteur utilise l’exécutable indiqué par
`MCC_Z3` s’il est défini, sinon `z3` dans le `PATH` ou, à défaut, la
bibliothèque `libz3` sous Linux.
Le rapport consigne les preuves dans `invariant_verdicts`.

Pour les cibles qui demandent plusieurs tirs, le moteur peut chercher un
témoin en priorité avant le BFS. Il classe les marquages selon les
déficits de jetons et, lorsqu’une suite de places alimente la cible,
selon l’avancement des jetons dans cette suite. La recherche réutilise
les tirs colorés et le quotient par symétrie. Son budget est partagé
entre les cibles et laisse l’essentiel du temps au BFS exact.
`cardinality-witnesses.json` enregistre l’identifiant, le verdict, la
méthode et la profondeur de chaque témoin trouvé.

Cette stratégie conserve les marquages visités sans construire le
graphe des arcs. Elle s’arrête quand tous les verdicts sont établis.
Si la file s’épuise, les `EF` en attente sont faux et les `AG` en
attente sont vrais, pour les formules non niées. Une formule hors de
ce fragment déclenche l’évaluation CTL habituelle.

## Quoi faire ensuite ?

1. **Rejouer en priorité les dépassements mémoire sous 16 Gio.** Le
   chargement PNML traite les éléments au fil de l’eau et indexe les arcs
   dès que leurs extrémités sont connues. Pour les réseaux colorés,
   l’importeur écarte les arcs pendant la lecture des correspondances et
   journalise séparément le dépliage, la vérification des identifiants
   et le chargement du P/T. Reprendre les anciens dépassements en
   distinguant ces étapes des réductions et de l’exploration. Rejouer les
   timeouts sous le budget de référence avant de les classer comme
   blocages persistants.
   [Campagne de 16 h](runs/autostrat-2026-16h-v1/summary.json) · [Reprise d’une heure](runs/autostrat-retries-1h-v1/summary.json) · [Lecture PNML](../lib_mcc/pnml.ml)
2. **Réduire le coût des prédécesseurs du produit LTL.** Les premiers
   profils à 900 s montrent que ce calcul domine les formules 00 et 01
   d’UtilityControlRoom. Mesurer la taille des ensembles en entrée et
   en sortie de chaque prédécesseur, puis tester l’intégration des
   gardes de Büchi au calcul de ces ensembles. Garder la formule 03
   de SwimmingPool comme second témoin. GPUForwardProgress passe
   avec 900 s et peut servir à contrôler les verdicts.
   [Reprises profilées à 900 s](runs/ltl-product-profile-900s-v1/summary.json)
3. **Mesurer le travail restant après le renommage par tour.** Le profil
   à masque fixe réunit désormais les images dans leur cadre de sortie
   commun avant de les renommer. À quatre minutes, le temps mesuré du
   renommage passe de 58,9 à 14,9 s sur Erlangen et de 85,4 à 15,5 s sur
   NoC3x3-1A. Erlangen atteint le tour 64 en 195,2 s lors du nouvel essai
   contre 166,9 s auparavant. NoC3x3 avance jusqu’au relevé du tour 27
   contre 26. Les deux modèles expirent encore. Comparer les autres
   opérations à travail égal sur ces cas.
   [Profilages initiaux](runs/mcc-targeted-profiles-v1/summary.json) · [Renommage par tour](runs/nupn-rename-once-240s-v1/summary.json)
4. **Tester un changement à la fois sur les cas profilés.** Comparer au
   profil actuel sous les mêmes limites de 15 min et 16 Gio. Garder
   HealthRecord-15 et -16 comme témoins avec des comptes exacts. Élargir
   ensuite le panel pour mesurer les nouveaux cas résolus, le temps total
   et le pic mémoire sur d’autres familles.
5. **Profiler l’exploration après entrelacement.** L’ordre PNML bloque
   dans les gardes de `Wsr3Started` sur CloudOps et de `F62` sur
   CircularTrains-192. Le choix de pivots selon les gardes a conservé les
   reconstructions sur ces deux modèles. L’entrelacement débloque leur
   compilation. Sur CircularTrains, la construction des prédicats prend
   encore 56,6 s. Mesurer le coût des images, des renommages de cadres et
   de la croissance de la frontière pour comprendre le nouveau blocage.
   [Profilages ciblés](runs/mcc-targeted-profiles-v1/summary.json) · [Essai entrelacé](runs/bit-interleaved-120s-v1/summary.json)
6. **Mesurer le niveau au MCC.** Préparer une exécution avec le BenchKit
   officiel sur un panel représentatif de familles P/T et colorées.

## Procédures historiques

Ces procédures servent à reprendre les campagnes nommées ci-dessous,
avec leur état local et leur binaire d’origine.

### Prototype de diagramme à interface partagée

Le module `Interface_space` et ses tests conservent le prototype. Dans
le solveur MCC actuel, la sélection de cette branche est désactivée.
Le prototype renvoie les comptes d’états et de blocages. Il ne
fournit pas le nombre de tirs ni les deux maxima de jetons attendus
pour `StateSpace`.
[Prototype](../lib_mcc/interface_space.ml) · [Intégration MCC](../lib_mcc/solver.ml)

Le diagramme de décision `interface_mdd` conserve les combinaisons de marquages
conjointement atteignables et compte ses chemins par mémoïsation.
Les blocs dont le marquage initial, les gardes et les effets coïncident sont
regroupés en classes échangeables. Le diagramme explore un représentant
par orbite de permutations et restitue les comptes exacts par coefficients
multinomiaux, y compris pour les blocages.
Entre deux changements de l’interface, le solveur ferme les transitions
locales de chaque bloc avec les gardes valides pour le marquage partagé
courant. Les tours du journal comptent ensuite les échanges qui modifient
l’interface. Lorsque la fermeture ou l’image saturée dépasse son budget de
construction, le solveur reprend au marquage initial avec des tirs simples.
Le journal indique la phase en cours et celle qui a déclenché le repli.
Les permutations proposées pour les ressources partagées sont vérifiées
sur le marquage initial, les gardes et les effets, y compris les
renommages induits dans les blocs. Quand les permutations certifient des
colonnes de ressources indépendantes, le diagramme conserve une seule
tranche par orbite de l’interface. Il ferme les images locales sous les
permutations qui fixent cette tranche et pondère les comptes par la taille
de l’orbite. Dans les autres cas, il réutilise le calcul d’une tranche
pour ses symétriques.
Pour une grande classe échangeable, le solveur peut représenter les
marquages locaux par leurs effectifs positifs. Un tir enlève une unité à
l’effectif source et l’ajoute à l’effectif cible. Les nombres d’états et de
blocages conservent leurs poids multinomiaux. Pendant l’exploration, un essai
borné compare une image du même front dans les deux représentations. Le
solveur réévalue le choix lorsque les allocations augmentent fortement ou
après 16 tours, jusqu’à cinq mesures par classe. Il peut basculer dans les
deux sens. Lors des images de moins de 50 ms, les allocations d’octets
servent de critère principal, avec une limite sur les allocations de
nœuds. Le journal `encoding_trials`
détaille le temps de conversion, le temps de calcul et de renommage, ainsi
que les allocations de nœuds et d’octets. `histogram_classes` indique les
classes qui utilisent les effectifs.
Le journal indique le nombre de blocs, la largeur du plus gros cadre local
en places et le pic de nœuds internés.

### Diagnostic historique sur dix timeouts

Le plan [`timeout-extension-1h.json`](analysis/pilot-2026-other-exams-v1/timeout-extension-1h.json)
reprend dix essais `TIMEOUT` de la campagne adaptative, avec exactement les
mêmes options et une limite individuelle de 3 600 secondes. Il couvre dix
familles : huit cas dont le dernier checkpoint était la résolution, un cas en
évaluation des propriétés et un en préparation. Les essais sont séquentiels,
avec 4 workers et cgroup v2 de 16 Gio ; durée maximale totale des workers :
10 heures.

La campagne a terminé ses dix essais en environ 5 h 43. Bilan de 4 `SOLVED`,
2 `TIMEOUT` et 4 `UNSUPPORTED`. Le budget d’une heure servait à diagnostiquer
la résolution avec les anciens profils. [Rapport du diagnostic](runs/timeout-extension-1h-v1/summary.json)

Depuis le shell cgroup délégué décrit dans la section suivante,
vérifier puis lancer.

```sh
python3 analysis_mcc/run_timeout_extensions.py --dry-run

python3 analysis_mcc/run_timeout_extensions.py --budget 11h
```

Le budget de 11 heures laisse une heure d’orchestration en plus des dix limites
de worker. La campagne `timeout-extension-1h-v1` reprend les essais déjà
terminés si elle est interrompue et n’écrit aucune sélection YAML. Le bilan et
les journaux sont dans `data_mcc/runs/timeout-extension-1h-v1/`. Modifier le
plan ou le binaire exige un nouveau nom de campagne.

### Reprendre le sweep historique à bornes adaptatives

Le budget est cumulatif : `48h` signifie 48 heures au total, donc jusqu’à
24 heures supplémentaires après le budget déjà consommé. Garder le même nom,
les mêmes examens, le même manifeste et le même binaire. Le sweep ignore les
clés déjà inscrites dans `campaign.json` et reprend les essais inachevés.

La commande doit être lancée depuis le shell qui dispose du cgroup v2 délégué.
Pour en ouvrir un sous systemd (Linux avec systemd 254 ou plus récent) :

```sh
systemd-run --user --pty --collect \
  --property=Delegate=memory \
  --property=DelegateSubgroup=supervisor \
  /bin/bash
```

Dans ce shell, depuis la racine du dépôt :

```sh
mcc_group=$(awk -F: '$1=="0" {print $3}' /proc/self/cgroup)
export MCC_CGROUP_ROOT="/sys/fs/cgroup${mcc_group%/supervisor}"
printf '+memory\n' > "$MCC_CGROUP_ROOT/cgroup.subtree_control"
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba

_build/default/bin/mcc.exe sweep \
  --edition 2026 \
  --budget 48h \
  --campaign pilot-2026-bound-adaptive-v1 \
  --exam-first \
  --instances-file data_mcc/analysis/pilot-2026-other-exams-v1/bound-exceeded-models.txt \
  --exams OneSafe,StableMarking,QuasiLiveness,Liveness,UpperBounds,ReachabilityCardinality,ReachabilityFireability,CTLCardinality,CTLFireability,LTLCardinality,LTLFireability
```

Ne pas modifier `references.json`, le catalogue, les scripts de campagne ou le
binaire avant cette reprise : leur identité est vérifiée contre l’état déjà
enregistré. Les résultats courants sont dans
`data_mcc/runs/pilot-2026-bound-adaptive-v1/campaign.json` et `trial-*/`.

## Procédures actuelles

### Installer, compiler et lancer les tests MCC

```sh
opam install . --deps-only
eval "$(opam env)"
dune build bin/mcc.exe
dune runtest test_mcc

MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
python3 test_mcc/test_converters.py
```

Pour soumettre un essai du corpus depuis ce dépôt, utiliser le
[service mcc-bench](#soumettre-un-essai-et-consulter-le-résultat).
La commande ci-dessous sert à vérifier le binaire sur le petit modèle
de test inclus dans le dépôt.

```sh
dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam StateSpace --strategy bfs-frontier --workers 4 \
  --memory 16GiB --timeout 30
```

Pour `StateSpace`, `--multispace auto` essaie deux encodages binaires locaux lorsque
le réseau P/T possède une paire de places de contrôle exclusives, un passage
irréversible et des bornes certifiées pour les places stockées. Il exécute
une fermeture BFS par mode. Le résultat
JSON indique le choix sous `result.multispace`, avec les largeurs locales,
le budget de variables du transfert et, le cas échéant, le motif de repli.
`--multispace off` permet de comparer avec le solveur habituel.
`--multispace force` passe outre l’estimation de coût, sous réserve de
certificats valides et de deux encodages locaux plus étroits.

### Rejouer le profil NUPN à masque fixe

Soumettre un essai du panel au service avec le profil NUPN à masque fixe.

```sh
curl -fsS -i http://127.0.0.1:8765/api/v1/tests \
  -H 'Content-Type: application/json' \
  -d '{
    "instance": "HealthRecord-PT-15",
    "exam": "StateSpace",
    "options": {
      "bound": "auto",
      "encoding": "nupn",
      "order": "force",
      "strategy": "bfs-frontier",
      "relation": "groups-fixed-mask",
      "relation-group-divisor": 4
    }
  }'
```

Le [lanceur de la campagne ciblée](runs/nupn-fixed-mask-campaign-v1/benchmark.py)
enregistre le binaire, le plan, l’isolation cgroup et la comparaison aux comptes
exacts de tedd. Pour comparer des temps, reprendre cette isolation. La
[commande exacte de chaque essai](runs/nupn-fixed-mask-campaign-v1/summary.json)
est accessible via son `result_path`.

### Analyser un sweep terminé

Les rapports des campagnes automatiques archivées sont dans `summary.json`.
Pour un sweep doté d’un `campaign.json`, l’analyseur produit
`report.json`, `next_trials.json` et `trials.csv`.

```sh
python3 analysis_mcc/analyze_campaign.py \
  --campaign data_mcc/runs/pilot-2026-bound-adaptive-v1 \
  --output /tmp/mcc-bound-adaptive-analysis
```

### Acquisition du corpus et examen coloré

```sh
dune exec bin/mcc.exe -- fetch --edition 2026
dune exec bin/mcc.exe -- index --edition 2026
dune exec bin/mcc.exe -- list --edition 2026

dune exec bin/mcc.exe -- --inspect-colored data_mcc/fixtures/colored-bindings.pnml
dune exec bin/mcc.exe -- data_mcc/fixtures/colored-bindings.pnml \
  --exam Liveness --workers 1
```

`--bound auto` agrandit les seules places ayant débordé ; `--bound N` reste une
limite stricte. Les états sont comptés exactement. Les statuts de fin sont
`SOLVED`, `UNSUPPORTED`, `TIMEOUT`, `OUT_OF_MEMORY`, `BOUND_EXCEEDED`,
`INVALID_INPUT` ou `INTERNAL_ERROR`. Table prend le relais si l’encodage
symbolique dépasse 65 536 variables.

Pour la conception détaillée des moteurs ROBDD, voir la
[spécification algorithmique](../mcc_algorithms.md). Pour retrouver les
rapports locaux et les exports versionnés, voir
[où trouver les résultats](#où-trouver-les-résultats-).

## Contrat local du solveur MCC

En mode normal, `StateSpace` fournit quatre mesures exactes : `states`,
`transitions` (tirs), `max_token_per_marking` (maximum total) et
`max_token_in_place` (maximum par place). Avec `--diagnostics true`, une
exploration complète fournit aussi les comptes d’états pour les examens de
propriétés, les blocages et les nœuds ROBDD lorsque la représentation le permet.
Les champs optionnels non calculés valent `null`, jamais un zéro implicite.
Le comptage séparé des nœuds porte `nodes_source: "count_nodes"` ; son temps
`timings.count_nodes` est distinct de `timings.count_exact`. Les sous-temps de
`counting` totalisent `count_exact`. Les réponses exactes déjà acquises restent
disponibles après interruption. Une preuve de non-bornitude rend
`state_space_finite: false` et conserve les métriques finies à `null`.

La vivacité colorée porte sur les transitions d’origine : chacune doit pouvoir
redevenir tirable depuis tout marquage atteignable, pour au moins une de ses
liaisons. Une transition sans liaison possible est non vivante ; un réseau
sans transition satisfait la conjonction vide. Les réductions doivent conserver
ces obligations originales.

Le budget mémoire utilise le RSS du processus. Un lanceur qui entre réellement
dans un cgroup dédié transmet son chemin par `MCC_MEMORY_CGROUP` ; dans ce cas
seulement, le lecteur prend aussi en compte `memory.current`. Un groupe parent
partagé n’est pas imputé au solveur. Sous `RLIMIT_AS`, un échec du chargeur à
mapper une bibliothèque est classé `OUT_OF_MEMORY` ; une bibliothèque absente
reste une erreur interne.

Le service `mcc-bench` transmet `MCC_SCRIPT_DIR` et `MCC_NATIVE_WORKER` à
chaque essai : les scripts restent accessibles après copie de l’exécutable,
et le dépliage natif utilise exactement le même binaire figé que le solveur.

Les scripts internes sont résolus dans `MCC_SCRIPT_DIR` lorsqu’il est défini,
sinon dans `../scripts` par rapport au répertoire de l’exécutable. Les ressources
sont déclarées dans Dune ; les workers peuvent être lancés hors du dépôt avec
des chemins d’entrée absolus. Le maximum total évite une addition ROBDD globale
si le marquage initial atteint la somme de bornes individuellement certifiées ;
les planchers d’encodage ne sont pas des certificats.
