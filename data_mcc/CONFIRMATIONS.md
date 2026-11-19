# Bornes initiales et confirmations — ajustement v5

Les campagnes v5, v6 et v7 sont terminées : voir leurs bilans [v5](confirmation-2026-v5-report.json), [v6](confirmation-2026-v6-report.json) et [v7](confirmation-2026-v7-report.json). La v7 confirme les optimisations de comptage et fait passer SupplyChain à trois succès sur trois. La [version v6 optimise la préparation](PREPARATION_OPTIMIZATION.md) et porte le nombre de succès de 21 à 30 sur les 48 essais. Les commandes v5 ci-dessous documentent la campagne historique ; toute nouvelle version exige un nouveau nom de campagne.

La correction et le pilote des 48 confirmations sont implémentés et testés.
Le binaire a été recompilé ; aucun installateur supplémentaire n'est nécessaire.
Les campagnes précédentes et les sélections YAML sont conservées.

## Correction du domaine initial

Avec l'encodage structurel par défaut et `--bound auto`, une place non certifiée
commence maintenant à `max(1, marquage initial)`. Cette valeur reste une limite
provisoire du domaine : `certificate` reste faux et `initial_floor` indique son
origine dans les diagnostics. L'oracle explicite utilise les mêmes bornes par
place. La référence historique `--reduction none` conserve son ancien encodage
uniforme ; fournir une borne explicite pour ce contrôle.

Un plafond explicite, par exemple `--bound 1`, conserve son sens. Les tirs sortant
du domaine produisent toujours `BOUND_EXCEEDED`. Le nombre de bits courants et
temporaires est recalculé avant compilation ; un besoin supérieur à 256 reste
`UNSUPPORTED`.

Les [54 anciens refus initiaux ont été réexaminés](initial-bounds-v5-validation.json),
avec cinq secondes et 2 Gio par analyse :

| Résultat de la préparation binaire automatique | Modèles |
|---|---:|
| Marquage initial représentable et capacité admissible | 47 |
| Marquage initial représentable, plus de 256 variables | 5 |
| Analyse encore inconnue après le délai | 2 |

Ces 47 admissions ne sont pas des résolutions. Trois
[essais locaux courts](initial-bounds-v5-smokes.json) avancent désormais au-delà
du contrôle initial, puis rencontrent un dépassement lors d'un tir. Ils ne sont
pas des mesures de sélection cgroup.

## Les 48 confirmations

La [proposition issue des huit heures](analysis/pilot-2026-v4/next_trials.json)
contient huit couples modèle/examen. Chaque couple compare un profil de base et
un profil alternatif, répétés trois fois, avec alternance de l'ordre de passage.

Depuis la racine du projet, examiner le plan sans lancer de calcul :

```sh
python3 analysis_mcc/run_confirmations.py --dry-run
```

Puis, dans le shell cgroup déjà configuré pour les campagnes précédentes :

```sh
python3 analysis_mcc/run_confirmations.py \
  --campaign confirm-2026-v5 --budget 1h
```

Les essais sont séquentiels : un processus neuf, 4 workers, cgroup de 16 Gio sans
swap, budget natif de 12 Gio et délai complet de 30 secondes pour chacun. Le
budget global d'une heure est une limite, pas une durée imposée ; le pilote sort
dès les 48 essais terminés. La somme des plafonds workers est de 24 minutes, à
laquelle s'ajoutent les frais d'orchestration. S'il reste moins de 30 secondes,
le pilote attend une reprise plutôt que raccourcir un côté de la comparaison.

Relancer exactement la même commande reprend les essais manquants. `--budget 2h`
prolonge jusqu'à deux heures cumulées. Les répétitions ont des identifiants
propres ; un résultat sauvegardé avant une interruption est récupéré sans refaire
le calcul. Un verrou empêche deux pilotes sur la même campagne.

Les modèles, propriétés, plan, sources et exécutable sont vérifiés par empreinte.
Le pilote conserve une copie du binaire. Une modification du code ou du plan
exige un nouveau nom de campagne. Les anciens résultats conclusifs servent de
contrôle supplémentaire ; tout désaccord est conservé et empêche une comparaison
valide.

Sorties dans `data_mcc/runs/confirm-2026-v5/` :

- `campaign.json` : progression, version et essais terminés ;
- `trial-*/` : paramètres, JSON, stdout/stderr et statistiques de chaque essai ;
- `summary.json` : médianes, étendues et écarts absolus médians par rôle.

Le résumé ne calcule un rapport de temps que si les trois répétitions des deux
rôles sont résolues et concordantes. Des timeouts ne sont jamais remplacés par
un temps fictif de 30 secondes. Trois timeouts du profil de base face à trois
succès alternatifs sont signalés comme un gain de couverture confirmé, sans
inventer de facteur d'accélération. Aucune sélection YAML n'est publiée par ce
pilote de confirmation.

## Vérifications réalisées

```sh
OCAMLPATH=/tmp/mcc-deps/lib dune build @all
OCAMLPATH=/tmp/mcc-deps/lib dune runtest test_mcc
python3 -m unittest discover -s analysis_mcc -p 'test_*.py'

MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold \
python3 test_mcc/test_converters.py
```

Les tests couvrent le domaine initial non certifié, les six moteurs, les
encodages binary/one-hot, les traces, les limites explicites, les grands entiers,
les débordements pendant l'exploration et la capacité native. Les tests du pilote
utilisent des doubles explicites de workers/cgroups : reprise, résultat orphelin,
refus d'une version modifiée, verrou, absence d'isolation, répétitions équilibrées
et rejet des désaccords.

Le contrôle d'infrastructure réel, conservé dans
`runs/validation-confirm-v5/`, a refusé de démarrer les workers : cet environnement
ne peut pas écrire dans `/sys/fs/cgroup`. Il contient zéro essai. Les campagnes réelles v5 et v6 ont ensuite été
exécutées depuis le terminal délégué de l'utilisateur ; leurs rapports sont
liés en tête de ce document.

Les anciens rapports et campagnes v4 restent consultables. Pour une nouvelle
campagne générale après cette correction, recalculer un rapport de préparation
avec un nouveau nom (`preparation-2026-v5.json`) et utiliser `pilot-2026-v5` ; le
pilote ciblé ci-dessus n'exige pas de recalculer tout le corpus.
