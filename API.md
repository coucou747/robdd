# API du service `mcc-bench`

Ce guide complète `AGENTS.md` pour consulter les résultats, examiner une
régression et comparer des essais ou des campagnes. L’API est exposée par le
service local, par défaut sur `http://127.0.0.1:8765`. Les réponses sont en
JSON sauf les routes d’artefacts texte. Les horodatages sont stockés en UTC
(ISO 8601) ; les présenter dans le fuseau local du lecteur.

## Parcours conseillé

1. Soumettre un essai à `POST /api/v1/tests`. La réponse `202 Accepted`
   fournit son `id` et son `url`.
2. Consulter `GET /api/v1/tests/{id}` après la fin de l’essai. Lire
   `result.outcome`, `result.solver`, les mesures et les informations de build.
3. En cas de doute, consulter les journaux ou fichiers de diagnostic sous
   `/api/v1/tests/{id}/artifacts/{nom}`.
4. Pour une régression, ouvrir `GET /api/v1/regressions`, puis comparer les
   identifiants `before.id` et `after.id` avec
   `GET /api/v1/tests/compare?before={id}&after={id}`.
5. Pour comparer des campagnes, utiliser
   `GET /api/v1/campaigns/compare?before={archive}&after=active`.

Toutes les routes `GET` ci-dessous sont en lecture seule.

## Soumettre et consulter un essai

```sh
curl -fsS -i http://127.0.0.1:8765/api/v1/tests \
  -H 'Content-Type: application/json' \
  -d '{"instance":"Parking-PT-208","exam":"StateSpace"}'
```

Le corps exige une paire modèle–examen du catalogue. Des options peuvent être
ajoutées si elles sont acceptées par le service. La réponse `202` ressemble à :

```json
{"id":"UUID","url":"/api/v1/tests/UUID","state":"queued"}
```

`GET /api/v1/tests/{id}` renvoie l’essai complet :

```sh
curl -fsS http://127.0.0.1:8765/api/v1/tests/UUID | python3 -m json.tool
```

Les champs principaux sont `instance`, `exam`, `source` (`api` ou
`background`), `options`, `state`, `attempts`, `queued_at`, `started_at`,
`finished_at` et `result`. Les dates ont un décalage UTC explicite. Tant que
`state` vaut `queued` ou `running`, le résultat final n’est pas disponible.

Dans `result`, `outcome` prend les valeurs `success`, `timeout`, `memory` ou
`internal-fail`. `solver.status` est le statut précis du moteur ; `solver.result`
contient ses réponses. `elapsed_seconds`, `cgroup_peak_bytes`, `timeout_seconds`,
`memory_bytes` et `cpus` décrivent les ressources. `build` identifie la
compilation utilisée. `solver.partial` indique une réponse partielle ;
`solver.reference_disagreement` indique un désaccord avec une référence.
Consulter le JSON complet pour les diagnostics propres à l’examen et au solveur.

### Parcourir l’historique

`GET /api/v1/tests` renvoie les essais du plus récent au plus ancien. Filtres :

| Paramètre | Valeurs |
| --- | --- |
| `state` | `queued`, `running`, `finished` |
| `outcome` | `success`, `timeout`, `memory`, `internal-fail` |
| `source` | `api`, `background` |
| `instance`, `exam` | Identifiants exacts |
| `limit`, `offset` | `limit` de 1 à 100 (défaut 50), `offset` ≥ 0 (défaut 0) |

La réponse contient `total`, `limit`, `offset` et `jobs`.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/tests?instance=Parking-PT-208&exam=StateSpace&limit=20' \
  | python3 -m json.tool
```

`GET /api/v1/summary` donne l’état global : couverture (`total`, `counts`),
essais `running` et `queued`, score global et scores par catégorie. `GET
/api/v1/cases` parcourt les couples du catalogue ; son filtre `outcome` accepte
aussi `not-tested`.

## Artefacts d’un essai

```text
GET /api/v1/tests/{id}/artifacts/{nom}?attempt=1&tail=65536
```

`attempt` est positif (défaut 1). `tail` sélectionne la fin du fichier en
octets, de 1 à 1 048 576 (défaut 65 536). Une ressource absente répond `404`.
Les noms actuellement autorisés sont :

```text
stdout.log                 stderr.log                 result.json
build.json                 progress.json              partial-result.json
bfs-profile.json           event-profile.json         image-cache-profile.json
ltl-profile.json           ltl-run-profile.json       ltl-schedule-profile.json
bdd-roots-profile.json
bound-history.json
auto-strategy-history.json colored-parametric.json    colored-fallback.json
colored-upper-witnesses.json ctl-lassos.json          paired-colored-ctl.json
paired-colored-ctl-certificate.json
certified-domain.json      certified-domain-application.json
state-space-witnesses.json ctl-isolated-profile.json
ctl-deadline-journal.jsonl structural-pruning.json
bit-order-comparison.json
deadlock-state-equation.json
forced-deadlock-prefix.json
```

`bit-order-comparison.json` décrit la comparaison A/B de l’auto-strat entre
les ordres `transition-interleaved` et `transition-contiguous`. Les deux
sondes parcourent la même séquence de transitions, répartie en quatre bandes
et triée par coût croissant dans chaque bande. Chaque ordre dispose de 20 s au
total, avec un maximum de 5 s par transition (40 s au plus pour les deux
ordres). Le rapport indique le nombre de transitions compilées, l’expiration
du budget, le temps écoulé, les nœuds ROBDD par transition, le total par ordre
et la taille de l’état initial.

Le choix privilégie d’abord l’ordre qui compile le plus de transitions. À
égalité, il privilégie celui qui n’a pas épuisé son budget. Les nœuds ne
départagent que deux sondes qui ont toutes deux terminé : le total des nœuds
natifs, puis le nombre de nœuds de l’état initial en cas d’égalité. Si les
deux sondes expirent après le même nombre de transitions, l’ordre de départ
`transition-interleaved` est conservé. Le solveur compile ensuite le modèle
complet une fois dans l’ordre retenu.

`ctl-deadline-journal.jsonl` enregistre les tentatives du planificateur CTL,
leur budget et leur durée, l’exception de sortie, ainsi que l’échéance
monotone demandée et effective côté C68MT. Il ajoute un événement terminal
pour les erreurs du solveur. Après 10 000 tentatives différées, MCC lève une
erreur interne après avoir écrit la dernière tentative dans ce journal.

L’option JSON `profile-robdd-ops: true` active les compteurs détaillés C68MT
sans activer le mode `diagnostics` ni ses changements de stratégie. Le profil
`ltl-run-profile.json` cumule chaque tranche du forward symbolique, ses deltas
ROBDD et la fenêtre temporelle LTL. Les deltas natifs exposent
`projection_variants` (lots, affectations et renommages fusionnés) et
`cache_contexts` (capacité, occupation, octets, remplacements et refus).
Le champ `cleared_entries` distingue les évictions dues au remplacement
d’un contexte des autres évictions du cache.

Pour comparer les stratégies LTL, conserver `auto-strat: true` et
`profile-robdd-ops: true`. La valeur `order: "transition-contiguous"` conserve
l'ordre des groupes issu des transitions et regroupe les bits de chaque champ.
`auto-strategy-history.json` indique l'ordre physique et le coût théorique des
bornes indépendantes pour les deux organisations des bits.
`ltl-schedule-profile.json` conserve le choix des groupes de propriétés ainsi
que les profils de chaque contexte terminé.

Exemple pour inspecter les dernières lignes d’un journal :

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/tests/UUID/artifacts/stderr.log?attempt=1&tail=65536'
```

## Régressions entre essais

`GET /api/v1/regressions` compare le dernier essai terminé de chaque couple de
la campagne cible au meilleur résultat antérieur compatible, archives incluses.
Les essais en attente ou en cours ne remplacent pas le dernier résultat terminé.

| Paramètre | Sens |
| --- | --- |
| `campaign` | `active` par défaut, ou identifiant d’archive |
| `scope` | `latest` par défaut ; `history` inclut les régressions historiques |
| `instance`, `exam` | Filtrer les couples |
| `limit`, `offset` | Pagination : 1–100 et ≥ 0 |

La réponse contient `campaign`, `scope`, `total`, `summary` et `regressions`.
Chaque entrée contient les instantanés `before` et `after`, `classification`,
`regressions`, `improvements`, les métriques et, si les empreintes le
permettent, les réponses et scores comparés. Les catégories de régression
comprennent la perte d’un succès, de réponses, de points ou un désaccord de
référence.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/regressions?scope=latest&limit=100' \
  | python3 -m json.tool
```

## Comparer deux essais

```text
GET /api/v1/tests/compare?before={uuid}&after={uuid}
```

Les deux identifiants peuvent désigner des essais actifs ou archivés, mais les
deux essais doivent être terminés. La réponse indique `same_input` : `true`
pour les mêmes empreintes, `false` pour des entrées incompatibles et `null`
quand une empreinte manque. En cas d’incompatibilité, les réponses et scores
ne sont pas comparés.

Les champs utiles sont :

- `before`, `after` : instantanés (identifiant, campagne, URL, options,
  empreintes, résultat, durée, mémoire et score) ;
- `classification`, `regressions`, `improvements` : qualification du changement ;
- `answers.lost`, `answers.gained`, `answers.changed` : réponses retirées,
  ajoutées ou modifiées, indexées par chemin ;
- `elapsed_seconds`, `cgroup_peak_bytes` : objets `before`, `after`, `delta`
  et `ratio` ;
- `options_changed`, `score` : différences de configuration et évolution
  des points vérifiés ou potentiels ;
- `diagnostics` : compteurs d’opérations et phases disponibles dans les
  fichiers de progression.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/tests/compare?before=UUID1&after=UUID2' \
  | python3 -m json.tool
```

## Comparer deux campagnes

```text
GET /api/v1/campaigns/compare?before={archive}&after=active
```

Les campagnes sont `active` ou les identifiants retournés par
`GET /api/v1/archives`. La comparaison utilise le dernier essai terminé de
chaque couple et renvoie `campaign_totals`, les compteurs `counts`, `total` et
la page `cases`.

Filtres possibles : `instance`, `exam`, `limit` (1–100), `offset` (≥ 0) et
`change`. Ce dernier accepte `all`, `regression`, `improvement`, `mixed`,
`unchanged`, `incompatible`, `only-before` ou `only-after`. `regression` inclut
les changements mixtes qui ont au moins une régression. `campaign_totals`
contient les totaux de couverture et de score avant/après, ainsi que leurs
écarts.

```sh
curl -fsS 'http://127.0.0.1:8765/api/v1/campaigns/compare?before=ARCHIVE_ID&after=active&change=regression' \
  | python3 -m json.tool
```

## Archives et réponses d’erreur

`GET /api/v1/archives` liste les archives. `GET /api/v1/archives/{archive}`
renvoie les métadonnées et le résumé figé ; ajouter `/summary`, `/cases` ou
`/tests` pour consulter respectivement le résumé, les couples ou les essais
archivés. Les routes de détail et d’artefact suivent les mêmes formes que pour
la campagne active, préfixées par `/api/v1/archives/{archive}`.

Erreurs usuelles : `400` paramètres ou JSON invalides, `404` identifiant ou
artefact inconnu, `409` essai non terminé pour une comparaison, `413` corps
trop volumineux et `415` type de contenu incorrect. Les POST d’essai et de
maintenance doivent viser le service local. Les opérations de redémarrage,
d’archivage ou d’effacement ne sont pas nécessaires pour analyser un résultat.
