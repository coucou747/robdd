# Mise à jour prête : examens génériques colorés

**Version installée le 17 novembre 2026, après la fin de `pilot-2026`.** Les instructions ci-dessous documentent le paquet de migration ; ne pas le réappliquer sur des sources modifiées depuis son installation. Elle a été développée et testée dans une copie isolée, afin de conserver la campagne `pilot-2026` en cours, conformément au choix de l’utilisateur. Le solveur, les scripts, les références et les YAML employés par cette campagne restent inchangés.

Les quatre examens OneSafe, StableMarking, QuasiLiveness et Liveness sont traduits sur les regroupements d’origine. La propriété XML et les correspondances sont conservées dans les journaux. Les sommes et activations sont compilées en BDD sans variables auxiliaires ; les correspondances manquantes ou ambiguës restent explicitement refusées.

Validation : 20 verdicts officiels sur cinq familles colorées, aucun désaccord ; 39 couples instance/examen P/T revérifiés, aucun désaccord ; tests MCC, tests de conversion réels et compilation complète réussis. CSRepetitions-COL-02 utilise une borne explicite de 2. Voir `validation.json`, `changes.patch` et les journaux ignorés par Git dans `data_mcc/runs/colored-generics-update/`.

## Installer après la campagne

Depuis la racine du dépôt :

```sh
python3 data_mcc/updates/colored-generics/install.py
```

L’installateur refuse de modifier les sources tant que la campagne est marquée `running`. Il vérifie les empreintes de tous les fichiers avant la première modification et refuse d’écraser des changements intervenus depuis la préparation. Il sauvegarde les anciennes sources dans `data_mcc/runs/colored-generics-install/`, applique la mise à jour, reconstruit le solveur et lance les tests MCC.

Pour vérifier les conditions sans installer :

```sh
python3 data_mcc/updates/colored-generics/install.py --check
```

Si le pilote a un autre nom, préciser `--campaign NOM`. Les résultats et configurations de la campagne précédente sont conservés. Une nouvelle campagne après changement du solveur doit employer un nouveau nom.

Exemple après installation :

```sh
export MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold
_build/default/bin/mcc.exe data_mcc/fixtures/colored-bindings.pnml --exam Liveness --workers 1
```

Le verdict attendu est `Liveness: true`, même si certaines liaisons dépliées restent mortes.
