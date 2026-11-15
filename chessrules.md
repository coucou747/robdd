# Vérification des règles de finales

Paramètres : `c68`, workers=4, segments=256, canonisation=auto. Temps total : 86.050 s.

Certification relative aux tables exhaustives calculées, sans règle des 50 coups. Ensembles physiques développés ; gain du camp nommé, indépendant du trait. Mat à zéro ; DTM en demi-coups ; coups du gagnant = (d+1)/2. Les compteurs FEN 0 1 sont conventionnels.

Définitions : pion sûr = roi défenseur non adjacent au pion, ou pion protégé par son roi. Les cases clés sont limitées à l’échiquier. La course garde le roi attaquant immobile, exige toute la colonne devant le pion libre de ce roi, autorise les poussées simples et le double pas initial, et quantifie toutes les réponses légales du roi défenseur jusqu’à une promotion dame ou tour non capturable et sans pat. Le carré de KPK-09 est géométrique, sans aide du roi attaquant.

| Matériel | W/D/L (s) | DTM (s) | Cumul (s) |
|---|---:|---:|---:|
| KvK | 0.470 | 0.000 | 0.470 |
| KQvK | 14.409 | 8.085 | 22.964 |
| KRvK | 6.317 | 7.887 | 37.168 |
| KBvK | 5.509 | 0.001 | 42.677 |
| KNvK | 3.928 | 0.001 | 46.606 |
| KvKQ | 0.183 | 3.101 | 49.889 |
| KvKR | 0.122 | 4.181 | 54.192 |
| KvKB | 0.128 | 0.008 | 54.328 |
| KvKN | 0.103 | 0.004 | 54.435 |
| KPvK | 1.693 | 8.377 | 64.505 |
| KvKP | 0.075 | 0.460 | 65.040 |

| Règle | Couleur | Trait | Domaine | Statut | Vérification (s) | Détail |
|---|---|---|---:|---|---:|---|
| KPK-01 | Blancs | Blancs | 97834 | valide | 1.011 | [détail](#resultat-0) |
| KPK-01 | Noirs | Noirs | 97834 | valide | 0.996 | [détail](#resultat-1) |
| KPK-02 | Blancs | Noirs | 73856 | valide | 0.997 | [détail](#resultat-2) |
| KPK-02 | Noirs | Blancs | 73856 | valide | 1.027 | [détail](#resultat-3) |
| KPK-03 | Blancs | Blancs | 2628 | valide | 0.004 | [détail](#resultat-4) |
| KPK-03 | Blancs | Noirs | 2628 | valide | 0.005 | [détail](#resultat-5) |
| KPK-03 | Noirs | Blancs | 2628 | valide | 0.004 | [détail](#resultat-6) |
| KPK-03 | Noirs | Noirs | 2628 | valide | 0.004 | [détail](#resultat-7) |
| KPK-04 | Blancs | Blancs | 4808 | valide | 0.004 | [détail](#resultat-8) |
| KPK-04 | Blancs | Noirs | 4840 | valide | 0.006 | [détail](#resultat-9) |
| KPK-04 | Noirs | Blancs | 4840 | valide | 0.005 | [détail](#resultat-10) |
| KPK-04 | Noirs | Noirs | 4808 | valide | 0.004 | [détail](#resultat-11) |
| KPK-05 | Blancs | Blancs | 220 | valide | 0.004 | [détail](#resultat-12) |
| KPK-05 | Blancs | Noirs | 220 | valide | 0.005 | [détail](#resultat-13) |
| KPK-05 | Noirs | Blancs | 220 | valide | 0.004 | [détail](#resultat-14) |
| KPK-05 | Noirs | Noirs | 220 | valide | 0.005 | [détail](#resultat-15) |
| KPK-06 | Blancs | Blancs | 4 | valide | 0.004 | [détail](#resultat-16) |
| KPK-06 | Blancs | Noirs | 4 | valide | 0.003 | [détail](#resultat-17) |
| KPK-06 | Noirs | Blancs | 4 | valide | 0.003 | [détail](#resultat-18) |
| KPK-06 | Noirs | Noirs | 4 | valide | 0.003 | [détail](#resultat-19) |
| KPK-07 | Blancs | Blancs | 710 | valide | 0.004 | [détail](#resultat-20) |
| KPK-07 | Blancs | Noirs | 710 | valide | 0.004 | [détail](#resultat-21) |
| KPK-07 | Noirs | Blancs | 710 | valide | 0.004 | [détail](#resultat-22) |
| KPK-07 | Noirs | Noirs | 710 | valide | 0.006 | [détail](#resultat-23) |
| KPK-08 | Blancs | Blancs | 650 | valide | 0.004 | [détail](#resultat-24) |
| KPK-08 | Blancs | Noirs | 650 | contre-exemple | 0.005 | [détail](#resultat-25) |
| KPK-08 | Noirs | Blancs | 650 | contre-exemple | 0.006 | [détail](#resultat-26) |
| KPK-08 | Noirs | Noirs | 650 | valide | 0.006 | [détail](#resultat-27) |
| KPK-09 | Blancs | Blancs | 63836 | contre-exemple | 0.015 | [détail](#resultat-28) |
| KPK-09 | Blancs | Noirs | 94390 | contre-exemple | 0.014 | [détail](#resultat-29) |
| KPK-09 | Noirs | Blancs | 94390 | contre-exemple | 0.015 | [détail](#resultat-30) |
| KPK-09 | Noirs | Noirs | 63836 | contre-exemple | 0.011 | [détail](#resultat-31) |
| KPK-10 | Blancs | Blancs | 8640 | contre-exemple | 0.009 | [détail](#resultat-32) |
| KPK-10 | Blancs | Noirs | 8912 | contre-exemple | 0.007 | [détail](#resultat-33) |
| KPK-10 | Noirs | Blancs | 8912 | contre-exemple | 0.010 | [détail](#resultat-34) |
| KPK-10 | Noirs | Noirs | 8640 | contre-exemple | 0.007 | [détail](#resultat-35) |
| KPK-M01 | Blancs | Blancs | 97834 | valide | 0.401 | [détail](#resultat-36) |
| KPK-M01 | Noirs | Noirs | 97834 | valide | 0.506 | [détail](#resultat-37) |
| KPK-M02 | Blancs | Blancs | 24060 | valide | 0.020 | [détail](#resultat-38) |
| KPK-M02 | Noirs | Noirs | 24060 | valide | 0.020 | [détail](#resultat-39) |
| KPK-M03 | Blancs | Noirs | 4 | valide | 1.547 | [détail](#resultat-40) |
| KPK-M03 | Noirs | Blancs | 4 | valide | 0.815 | [détail](#resultat-41) |
| KPK-M04 | Blancs | Noirs | 706 | valide | 0.022 | [détail](#resultat-42) |
| KPK-M04 | Noirs | Blancs | 706 | valide | 0.021 | [détail](#resultat-43) |
| KPK-M05 | Blancs | Blancs | 124960 | valide | 1.418 | [détail](#resultat-44) |
| KPK-M05 | Noirs | Noirs | 124960 | valide | 7.838 | [détail](#resultat-45) |
| KQK-01 | Blancs | Blancs | 144508 | valide | 0.086 | [détail](#resultat-46) |
| KQK-01 | Blancs | Noirs | 200896 | valide | 0.077 | [détail](#resultat-47) |
| KQK-01 | Noirs | Blancs | 200896 | valide | 0.076 | [détail](#resultat-48) |
| KQK-01 | Noirs | Noirs | 144508 | valide | 1.457 | [détail](#resultat-49) |
| KRK-01 | Blancs | Blancs | 175168 | valide | 0.107 | [détail](#resultat-50) |
| KRK-01 | Blancs | Noirs | 201700 | valide | 0.102 | [détail](#resultat-51) |
| KRK-01 | Noirs | Blancs | 201700 | valide | 0.237 | [détail](#resultat-52) |
| KRK-01 | Noirs | Noirs | 175168 | valide | 1.898 | [détail](#resultat-53) |
| MIN-01 | Blancs | Blancs | 193284 | valide | 0.003 | [détail](#resultat-54) |
| MIN-01 | Blancs | Noirs | 223944 | valide | 0.005 | [détail](#resultat-55) |
| MIN-01 | Noirs | Blancs | 223944 | valide | 0.002 | [détail](#resultat-56) |
| MIN-01 | Noirs | Noirs | 193284 | valide | 0.003 | [détail](#resultat-57) |
| MIN-02 | Blancs | Blancs | 205496 | valide | 0.003 | [détail](#resultat-58) |
| MIN-02 | Blancs | Noirs | 223944 | valide | 0.002 | [détail](#resultat-59) |
| MIN-02 | Noirs | Blancs | 223944 | valide | 0.003 | [détail](#resultat-60) |
| MIN-02 | Noirs | Noirs | 205496 | valide | 0.002 | [détail](#resultat-61) |

<a id="resultat-0"></a>

## KPK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Course bornée, trait attaquant, roi attaquant immobile, corridor libre ; aucune interception sur le trajet ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 97834 ; 1.011 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-1"></a>

## KPK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Course bornée, trait attaquant, roi attaquant immobile, corridor libre ; aucune interception sur le trajet ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 97834 ; 0.996 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-2"></a>

## KPK-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Course bornée, départ au trait défenseur, roi attaquant immobile, corridor libre ; aucune interception sur le trajet (double pas initial autorisé) ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 73856 ; 0.997 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-3"></a>

## KPK-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Course bornée, départ au trait défenseur, roi attaquant immobile, corridor libre ; aucune interception sur le trajet (double pas initial autorisé) ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 73856 ; 1.027 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-4"></a>

## KPK-03 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 2628 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-5"></a>

## KPK-03 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 2628 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-6"></a>

## KPK-03 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 2628 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-7"></a>

## KPK-03 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 2628 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-8"></a>

## KPK-04 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4808 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-9"></a>

## KPK-04 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4840 ; 0.006 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-10"></a>

## KPK-04 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4840 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-11"></a>

## KPK-04 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4808 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-12"></a>

## KPK-05 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 220 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-13"></a>

## KPK-05 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 220 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-14"></a>

## KPK-05 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 220 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-15"></a>

## KPK-05 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 220 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-16"></a>

## KPK-06 — Blancs, trait Blancs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 4 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-17"></a>

## KPK-06 — Blancs, trait Noirs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-18"></a>

## KPK-06 — Noirs, trait Blancs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-19"></a>

## KPK-06 — Noirs, trait Noirs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 4 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-20"></a>

## KPK-07 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-21"></a>

## KPK-07 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-22"></a>

## KPK-07 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-23"></a>

## KPK-07 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.006 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-24"></a>

## KPK-08 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 650 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-25"></a>

## KPK-08 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **contre-exemple** ; domaine : 650 ; 0.005 s.

6 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
6K1/8/8/5k1P/8/8/8/8 b - - 0 1
```

<a id="resultat-26"></a>

## KPK-08 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **contre-exemple** ; domaine : 650 ; 0.006 s.

6 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/2K5/p7/8/8/1k6 w - - 0 1
```

<a id="resultat-27"></a>

## KPK-08 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 650 ; 0.006 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-28"></a>

## KPK-09 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 63836 ; 0.015 s.

25472 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/8/k3P3/8/8 w - - 0 1
```

<a id="resultat-29"></a>

## KPK-09 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 94390 ; 0.014 s.

25174 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/P7/k7/8/8 b - - 0 1
```

<a id="resultat-30"></a>

## KPK-09 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 94390 ; 0.015 s.

25174 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/p7/k7/8/8 w - - 0 1
```

<a id="resultat-31"></a>

## KPK-09 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 63836 ; 0.011 s.

25472 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/4p3/8/k7/8/8/8/K7 b - - 0 1
```

<a id="resultat-32"></a>

## KPK-10 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Blancs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8640 ; 0.009 s.

2126 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/k7/8/K7/8/P7/8/8 w - - 0 1
```

<a id="resultat-33"></a>

## KPK-10 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Blancs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8912 ; 0.007 s.

3058 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/k7/8/K7/8/P7/8/8 b - - 0 1
```

<a id="resultat-34"></a>

## KPK-10 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Noirs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8912 ; 0.010 s.

3058 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/p7/8/k7/8/K7 w - - 0 1
```

<a id="resultat-35"></a>

## KPK-10 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Noirs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8640 ; 0.007 s.

2126 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/p7/8/k7/8/K7 b - - 0 1
```

<a id="resultat-36"></a>

## KPK-M01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante.

Conclusion attendue : Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante. Résultat réel : **valide** ; domaine : 97834 ; 0.401 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-37"></a>

## KPK-M01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante.

Conclusion attendue : Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante. Résultat réel : **valide** ; domaine : 97834 ; 0.506 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-38"></a>

## KPK-M02 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent.

Conclusion attendue : Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent. Résultat réel : **valide** ; domaine : 24060 ; 0.020 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-39"></a>

## KPK-M02 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent.

Conclusion attendue : Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent. Résultat réel : **valide** ; domaine : 24060 ; 0.020 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-40"></a>

## KPK-M03 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante.

Conclusion attendue : Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante. Résultat réel : **valide** ; domaine : 4 ; 1.547 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-41"></a>

## KPK-M03 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante.

Conclusion attendue : Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante. Résultat réel : **valide** ; domaine : 4 ; 0.815 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-42"></a>

## KPK-M04 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle.

Conclusion attendue : Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle. Résultat réel : **valide** ; domaine : 706 ; 0.022 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-43"></a>

## KPK-M04 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle.

Conclusion attendue : Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle. Résultat réel : **valide** ; domaine : 706 ; 0.021 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-44"></a>

## KPK-M05 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1).

Conclusion attendue : Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1). Résultat réel : **valide** ; domaine : 124960 ; 1.418 s.

0 position(s) dans l’ensemble fautif. La partition vérifie l’absence de coup gagnant de distance < d−1 et l’existence d’un optimum ; les autres coups gagnants ont distance > d−1. Un exemple sous-optimal éventuel est distinct d’une violation.

Exemple (distinct d’un contre-exemple).

```chess
8/P7/k7/2K5/8/8/8/8 w - - 0 1
```

Coup : `a7a8r`.

Destination du même coup :

```chess
R7/8/k7/2K5/8/8/8/8 b - - 0 1
```

<a id="resultat-45"></a>

## KPK-M05 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1).

Conclusion attendue : Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1). Résultat réel : **valide** ; domaine : 124960 ; 7.838 s.

0 position(s) dans l’ensemble fautif. La partition vérifie l’absence de coup gagnant de distance < d−1 et l’existence d’un optimum ; les autres coups gagnants ont distance > d−1. Un exemple sous-optimal éventuel est distinct d’une violation.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/8/2k5/K7/p7/8 b - - 0 1
```

Coup : `a2a1r`.

Destination du même coup :

```chess
8/8/8/8/2k5/K7/8/r7 w - - 0 1
```

<a id="resultat-46"></a>

## KQK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 144508 ; 0.086 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 19 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/4k3/8/8/8/1Q6/K7 w - - 0 1
```

<a id="resultat-47"></a>

## KQK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 200896 ; 0.077 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 20 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4k3/8/8/1Q6/K7 b - - 0 1
```

<a id="resultat-48"></a>

## KQK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 200896 ; 0.076 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 20 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4K3/8/8/1q6/k7 w - - 0 1
```

<a id="resultat-49"></a>

## KQK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 144508 ; 1.457 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 19 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
k7/1q6/8/8/8/4K3/8/8 b - - 0 1
```

<a id="resultat-50"></a>

## KRK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 175168 ; 0.107 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 31 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4k3/8/2R5/8/K7 w - - 0 1
```

<a id="resultat-51"></a>

## KRK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 201700 ; 0.102 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/8/4k3/8/4R3/K7 b - - 0 1
```

<a id="resultat-52"></a>

## KRK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 201700 ; 0.237 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
k7/4r3/8/4K3/8/8/8/8 w - - 0 1
```

<a id="resultat-53"></a>

## KRK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 175168 ; 1.898 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 31 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4K3/8/2r5/8/k7 b - - 0 1
```

<a id="resultat-54"></a>

## MIN-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 193284 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-55"></a>

## MIN-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-56"></a>

## MIN-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.002 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-57"></a>

## MIN-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 193284 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-58"></a>

## MIN-02 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 205496 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-59"></a>

## MIN-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.002 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-60"></a>

## MIN-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-61"></a>

## MIN-02 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 205496 ; 0.002 s.

0 position(s) dans l’ensemble fautif. 
