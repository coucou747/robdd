# Essais MCC

Pour tout essai MCC demandé dans ce dépôt, utilise le service local `mcc-bench`.
Envoie le couple modèle–examen et les options éventuelles par
`POST http://127.0.0.1:8765/api/v1/tests`. Rends la main dès le retour
`202 Accepted` et communique l'identifiant et l'URL de suivi. Quand
l'utilisateur revient après la notification GNOME, récupère le résultat avec
`GET /api/v1/tests/{id}`.

Pour tester une modification du solveur, reconstruis d'abord
`dune build bin/mcc.exe` avec l'environnement opam du dépôt. Le service prend le
binaire disponible au démarrage de l'essai. Les commandes d'installation et
les exemples d'API figurent dans [la référence MCC](data_mcc/README.md#service-mcc-bench).
