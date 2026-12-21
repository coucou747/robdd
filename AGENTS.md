


## Interfaces

Produire ou revoir des fichiers `.mli` cohérents avec l'API publique
réelle. Un `.mli` est un contrat. Il doit être minimal, stable, lisible.
-   ne pas exposer :
    -   fonctions helpers
    -   types intermédiaires
    -   structures internes
-   exposer uniquement ce qui est nécessaire à l'usage
-   préférer types abstraits : type t

### Workflow

1.  ocamlc -i file.ml \> file.mli
2.  supprimer le bruit
3.  rendre les types internes abstraits
4.  vérifier avec dune build



## Build and test

Avant de conclure qu’une tâche est terminée :
1. exécuter `dune build`
2. exécuter `dune runtest`
3. si un fichier public change d’interface, vérifier aussi les `.mli`
4. si un bug est corrigé, ajouter un test de régression minimal

## Essais MCC

Pour tout essai MCC demandé dans ce dépôt, utilise le service local `mcc-bench`.
Envoie le couple modèle–examen et les options éventuelles par
`POST http://127.0.0.1:8765/api/v1/tests`. Rends la main dès le retour
`202 Accepted` et communique l'identifiant et l'URL de suivi. Quand
l'utilisateur revient après la notification GNOME, récupère le résultat avec
`GET /api/v1/tests/{id}`.

Pour tester une modification du solveur, reconstruis d'abord
`dune build bin/mcc.exe` avec l'environnement opam du dépôt. Le service prend le
binaire disponible au démarrage de l'essai. Les commandes d'installation et
les procédures générales figurent dans [la référence MCC](data_mcc/README.md#service-mcc-bench).
Pour consulter les formats des réponses et analyser les comparaisons, voir [API.md](API.md).
