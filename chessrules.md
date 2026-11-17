# Vérification des règles de finales

Paramètres : `c68mt`, workers=4, segments=256, canonisation=none. Temps total : 8306.626 s.

Certification relative aux tables exhaustives calculées, sans règle des 50 coups. Ensembles physiques développés ; gain du camp nommé, indépendant du trait. Mat à zéro ; DTM en demi-coups ; coups du gagnant = (d+1)/2. Les compteurs FEN 0 1 sont conventionnels.

Définitions : pion sûr = roi défenseur non adjacent au pion, ou pion protégé par son roi. Les cases clés sont limitées à l’échiquier. La course garde le roi attaquant immobile, exige toute la colonne devant le pion libre de ce roi, autorise les poussées simples et le double pas initial, et quantifie toutes les réponses légales du roi défenseur jusqu’à une promotion dame ou tour non capturable et sans pat. Le carré de KPK-09 est géométrique, sans aide du roi attaquant.

| Matériel | W/D/L (s) | DTM (s) | Cumul (s) |
|---|---:|---:|---:|
| KvK | 0.669 | 0.001 | 0.669 |
| KQvK | 4.586 | 6.605 | 11.860 |
| KRvK | 2.089 | 1.837 | 15.787 |
| KBvK | 1.377 | 0.004 | 17.168 |
| KNvK | 1.037 | 0.003 | 18.207 |
| KvKQ | 0.093 | 0.370 | 18.671 |
| KvKR | 0.083 | 0.405 | 19.159 |
| KvKB | 0.090 | 0.009 | 19.258 |
| KvKN | 0.074 | 0.008 | 19.341 |
| KPvK | 2.110 | 16.451 | 37.902 |
| KvKP | 0.106 | 1.499 | 39.507 |
| KQvKR | 169.727 | 342.901 | 552.135 |
| KQvKB | 147.442 | 538.314 | 1237.891 |
| KQvKN | 126.742 | 210.402 | 1575.035 |
| KRRvK | 33.085 | 41.119 | 1649.239 |
| KRvKQ | 1.257 | 163.935 | 1814.431 |
| KRvKB | 12.286 | 110.737 | 1937.455 |
| KRvKN | 53.858 | 157.877 | 2149.190 |
| KBQvK | 223.707 | 128.763 | 2501.661 |
| KBRvK | 112.898 | 88.159 | 2702.717 |
| KBBvK | 131.477 | 207.578 | 3041.772 |
| KBNvK | 271.431 | 214.711 | 3527.914 |
| KBvKQ | 3.411 | 13.706 | 3545.031 |
| KBvKR | 1.438 | 5.137 | 3551.606 |
| KNvKQ | 0.392 | 16.045 | 3568.043 |
| KNvKR | 1.780 | 22.902 | 3592.726 |
| KvKRR | 0.155 | 3.799 | 3596.679 |
| KvKBQ | 0.280 | 10.692 | 3607.651 |
| KvKBR | 0.191 | 8.079 | 3615.922 |
| KvKBB | 0.500 | 9.406 | 3625.829 |
| KvKBN | 1.109 | 18.834 | 3645.772 |
| KBPvK | 37.743 | 213.121 | 3896.636 |
| KvKBP | 4.001 | 14.665 | 3915.302 |

| Règle | Couleur | Trait | Domaine | Statut | Vérification (s) | Détail |
|---|---|---|---:|---|---:|---|
| KPK-01 | Blancs | Blancs | 97834 | valide | 4.006 | [détail](#resultat-0) |
| KPK-01 | Noirs | Noirs | 97834 | valide | 2.960 | [détail](#resultat-1) |
| KPK-02 | Blancs | Noirs | 73856 | valide | 2.786 | [détail](#resultat-2) |
| KPK-02 | Noirs | Blancs | 73856 | valide | 2.384 | [détail](#resultat-3) |
| KPK-03 | Blancs | Blancs | 2628 | valide | 0.005 | [détail](#resultat-4) |
| KPK-03 | Blancs | Noirs | 2628 | valide | 0.005 | [détail](#resultat-5) |
| KPK-03 | Noirs | Blancs | 2628 | valide | 0.005 | [détail](#resultat-6) |
| KPK-03 | Noirs | Noirs | 2628 | valide | 0.004 | [détail](#resultat-7) |
| KPK-04 | Blancs | Blancs | 4808 | valide | 0.007 | [détail](#resultat-8) |
| KPK-04 | Blancs | Noirs | 4840 | valide | 0.005 | [détail](#resultat-9) |
| KPK-04 | Noirs | Blancs | 4840 | valide | 0.004 | [détail](#resultat-10) |
| KPK-04 | Noirs | Noirs | 4808 | valide | 0.004 | [détail](#resultat-11) |
| KPK-05 | Blancs | Blancs | 220 | valide | 0.010 | [détail](#resultat-12) |
| KPK-05 | Blancs | Noirs | 220 | valide | 0.011 | [détail](#resultat-13) |
| KPK-05 | Noirs | Blancs | 220 | valide | 0.005 | [détail](#resultat-14) |
| KPK-05 | Noirs | Noirs | 220 | valide | 0.009 | [détail](#resultat-15) |
| KPK-06 | Blancs | Blancs | 4 | valide | 0.004 | [détail](#resultat-16) |
| KPK-06 | Blancs | Noirs | 4 | valide | 0.005 | [détail](#resultat-17) |
| KPK-06 | Noirs | Blancs | 4 | valide | 0.004 | [détail](#resultat-18) |
| KPK-06 | Noirs | Noirs | 4 | valide | 0.009 | [détail](#resultat-19) |
| KPK-07 | Blancs | Blancs | 710 | valide | 0.006 | [détail](#resultat-20) |
| KPK-07 | Blancs | Noirs | 710 | valide | 0.008 | [détail](#resultat-21) |
| KPK-07 | Noirs | Blancs | 710 | valide | 0.007 | [détail](#resultat-22) |
| KPK-07 | Noirs | Noirs | 710 | valide | 0.004 | [détail](#resultat-23) |
| KPK-08 | Blancs | Blancs | 650 | valide | 0.010 | [détail](#resultat-24) |
| KPK-08 | Blancs | Noirs | 650 | contre-exemple | 0.030 | [détail](#resultat-25) |
| KPK-08 | Noirs | Blancs | 650 | contre-exemple | 0.108 | [détail](#resultat-26) |
| KPK-08 | Noirs | Noirs | 650 | valide | 0.008 | [détail](#resultat-27) |
| KPK-09 | Blancs | Blancs | 63836 | contre-exemple | 0.082 | [détail](#resultat-28) |
| KPK-09 | Blancs | Noirs | 94390 | contre-exemple | 0.038 | [détail](#resultat-29) |
| KPK-09 | Noirs | Blancs | 94390 | contre-exemple | 0.037 | [détail](#resultat-30) |
| KPK-09 | Noirs | Noirs | 63836 | contre-exemple | 0.038 | [détail](#resultat-31) |
| KPK-10 | Blancs | Blancs | 8640 | contre-exemple | 0.025 | [détail](#resultat-32) |
| KPK-10 | Blancs | Noirs | 8912 | contre-exemple | 0.008 | [détail](#resultat-33) |
| KPK-10 | Noirs | Blancs | 8912 | contre-exemple | 0.018 | [détail](#resultat-34) |
| KPK-10 | Noirs | Noirs | 8640 | contre-exemple | 0.029 | [détail](#resultat-35) |
| KPK-M01 | Blancs | Blancs | 97834 | valide | 1.307 | [détail](#resultat-36) |
| KPK-M01 | Noirs | Noirs | 97834 | valide | 1.525 | [détail](#resultat-37) |
| KPK-M02 | Blancs | Blancs | 24060 | valide | 0.045 | [détail](#resultat-38) |
| KPK-M02 | Noirs | Noirs | 24060 | valide | 0.039 | [détail](#resultat-39) |
| KPK-M03 | Blancs | Noirs | 4 | valide | 6.148 | [détail](#resultat-40) |
| KPK-M03 | Noirs | Blancs | 4 | valide | 3.607 | [détail](#resultat-41) |
| KPK-M04 | Blancs | Noirs | 706 | valide | 0.263 | [détail](#resultat-42) |
| KPK-M04 | Noirs | Blancs | 706 | valide | 0.339 | [détail](#resultat-43) |
| KPK-M05 | Blancs | Blancs | 124960 | valide | 6.108 | [détail](#resultat-44) |
| KPK-M05 | Noirs | Noirs | 124960 | valide | 4.307 | [détail](#resultat-45) |
| MIN-01 | Blancs | Blancs | 193284 | valide | 0.005 | [détail](#resultat-46) |
| MIN-01 | Blancs | Noirs | 223944 | valide | 0.003 | [détail](#resultat-47) |
| MIN-01 | Noirs | Blancs | 223944 | valide | 0.004 | [détail](#resultat-48) |
| MIN-01 | Noirs | Noirs | 193284 | valide | 0.004 | [détail](#resultat-49) |
| MIN-02 | Blancs | Blancs | 205496 | valide | 0.004 | [détail](#resultat-50) |
| MIN-02 | Blancs | Noirs | 223944 | valide | 0.004 | [détail](#resultat-51) |
| MIN-02 | Noirs | Blancs | 223944 | valide | 0.003 | [détail](#resultat-52) |
| MIN-02 | Noirs | Noirs | 205496 | valide | 0.004 | [détail](#resultat-53) |
| MIN-03 | Blancs | Blancs | 2577900 | valide | 0.017 | [détail](#resultat-54) |
| MIN-03 | Blancs | Noirs | 3360948 | valide | 0.009 | [détail](#resultat-55) |
| MIN-03 | Noirs | Blancs | 3360948 | valide | 0.019 | [détail](#resultat-56) |
| MIN-03 | Noirs | Noirs | 2577900 | valide | 0.014 | [détail](#resultat-57) |
| BKP-01 | Blancs | Blancs | 22008 | valide | 0.038 | [détail](#resultat-58) |
| BKP-01 | Blancs | Noirs | 22008 | valide | 0.013 | [détail](#resultat-59) |
| BKP-01 | Noirs | Blancs | 22008 | valide | 0.044 | [détail](#resultat-60) |
| BKP-01 | Noirs | Noirs | 22008 | valide | 0.014 | [détail](#resultat-61) |
| WDL-01 | Blancs | Blancs | 82053262 | valide | 71.443 | [détail](#resultat-62) |
| WDL-01 | Noirs | Noirs | 75387062 | valide | 50.382 | [détail](#resultat-63) |
| WDL-02 | Blancs | Blancs | 50789950 | valide | 16.916 | [détail](#resultat-64) |
| WDL-02 | Blancs | Noirs | 52217578 | valide | 14.565 | [détail](#resultat-65) |
| WDL-02 | Noirs | Blancs | 50789950 | valide | 13.340 | [détail](#resultat-66) |
| WDL-02 | Noirs | Noirs | 52217578 | valide | 10.056 | [détail](#resultat-67) |
| DTM-01 | Blancs | Blancs | 82053262 | valide | 1503.393 | [détail](#resultat-68) |
| DTM-01 | Noirs | Noirs | 75387062 | contre-exemple | 1221.940 | [détail](#resultat-69) |
| DTM-02 | Blancs | Noirs | 82476888 | valide | 711.383 | [détail](#resultat-70) |
| DTM-02 | Noirs | Blancs | 72926080 | valide | 640.195 | [détail](#resultat-71) |
| KQK-01 | Blancs | Blancs | 144508 | valide | 0.074 | [détail](#resultat-72) |
| KQK-01 | Blancs | Noirs | 200896 | valide | 0.070 | [détail](#resultat-73) |
| KQK-01 | Noirs | Blancs | 200896 | valide | 0.073 | [détail](#resultat-74) |
| KQK-01 | Noirs | Noirs | 144508 | valide | 0.070 | [détail](#resultat-75) |
| KRK-01 | Blancs | Blancs | 175168 | valide | 0.102 | [détail](#resultat-76) |
| KRK-01 | Blancs | Noirs | 201700 | valide | 0.112 | [détail](#resultat-77) |
| KRK-01 | Noirs | Blancs | 201700 | valide | 0.108 | [détail](#resultat-78) |
| KRK-01 | Noirs | Noirs | 175168 | valide | 0.083 | [détail](#resultat-79) |
| KBBK-01 | Blancs | Blancs | 2503608 | valide | 2.958 | [détail](#resultat-80) |
| KBBK-01 | Blancs | Noirs | 2814040 | valide | 2.648 | [détail](#resultat-81) |
| KBBK-01 | Noirs | Blancs | 2814040 | valide | 2.683 | [détail](#resultat-82) |
| KBBK-01 | Noirs | Noirs | 2503608 | valide | 2.721 | [détail](#resultat-83) |
| KBNK-01 | Blancs | Blancs | 10822184 | valide | 6.423 | [détail](#resultat-84) |
| KBNK-01 | Blancs | Noirs | 11188168 | valide | 4.575 | [détail](#resultat-85) |
| KBNK-01 | Noirs | Blancs | 11188168 | valide | 0.032 | [détail](#resultat-86) |
| KBNK-01 | Noirs | Noirs | 10822184 | valide | 4.708 | [détail](#resultat-87) |
| KRRK-01 | Blancs | Blancs | 4162592 | valide | 0.460 | [détail](#resultat-88) |
| KRRK-01 | Blancs | Noirs | 6810712 | contre-exemple | 1.445 | [détail](#resultat-89) |
| KRRK-01 | Noirs | Blancs | 6810712 | contre-exemple | 1.463 | [détail](#resultat-90) |
| KRRK-01 | Noirs | Noirs | 4162592 | valide | 0.382 | [détail](#resultat-91) |
| KQKR-01 | Blancs | Blancs | 8863768 | valide | 9.987 | [détail](#resultat-92) |
| KQKR-01 | Blancs | Noirs | 7062680 | valide | 4.928 | [détail](#resultat-93) |
| KQKR-01 | Noirs | Blancs | 7062680 | valide | 0.615 | [détail](#resultat-94) |
| KQKR-01 | Noirs | Noirs | 8863768 | valide | 5.274 | [détail](#resultat-95) |
| KQKB-01 | Blancs | Blancs | 8925252 | valide | 6.708 | [détail](#resultat-96) |
| KQKB-01 | Blancs | Noirs | 9097332 | valide | 4.684 | [détail](#resultat-97) |
| KQKB-01 | Noirs | Blancs | 9097332 | valide | 0.033 | [détail](#resultat-98) |
| KQKB-01 | Noirs | Noirs | 8925252 | valide | 3.282 | [détail](#resultat-99) |
| KQKN-01 | Blancs | Blancs | 8894128 | valide | 3.686 | [détail](#resultat-100) |
| KQKN-01 | Blancs | Noirs | 10088688 | valide | 5.401 | [détail](#resultat-101) |
| KQKN-01 | Noirs | Blancs | 10088688 | valide | 0.026 | [détail](#resultat-102) |
| KQKN-01 | Noirs | Noirs | 8894128 | valide | 9.719 | [détail](#resultat-103) |
| KRKN-01 | Blancs | Blancs | 5210920 | valide | 4.684 | [détail](#resultat-104) |
| KRKN-01 | Blancs | Noirs | 1364800 | valide | 2.415 | [détail](#resultat-105) |
| KRKN-01 | Noirs | Blancs | 1364800 | valide | 0.037 | [détail](#resultat-106) |
| KRKN-01 | Noirs | Noirs | 5210920 | valide | 3.878 | [détail](#resultat-107) |
| KRKB-01 | Blancs | Blancs | 3787160 | valide | 1.830 | [détail](#resultat-108) |
| KRKB-01 | Blancs | Noirs | 381888 | valide | 0.784 | [détail](#resultat-109) |
| KRKB-01 | Noirs | Blancs | 381888 | valide | 0.030 | [détail](#resultat-110) |
| KRKB-01 | Noirs | Noirs | 3787160 | valide | 1.722 | [détail](#resultat-111) |

<a id="resultat-0"></a>

## KPK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Course bornée, trait attaquant, roi attaquant immobile, corridor libre ; aucune interception sur le trajet ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 97834 ; 4.006 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-1"></a>

## KPK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Course bornée, trait attaquant, roi attaquant immobile, corridor libre ; aucune interception sur le trajet ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 97834 ; 2.960 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-2"></a>

## KPK-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Course bornée, départ au trait défenseur, roi attaquant immobile, corridor libre ; aucune interception sur le trajet (double pas initial autorisé) ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 73856 ; 2.786 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-3"></a>

## KPK-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Course bornée, départ au trait défenseur, roi attaquant immobile, corridor libre ; aucune interception sur le trajet (double pas initial autorisé) ; promotion Q/R non capturable et sans pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 73856 ; 2.384 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-4"></a>

## KPK-03 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 2628 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-5"></a>

## KPK-03 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 2628 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-6"></a>

## KPK-03 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 2628 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-7"></a>

## KPK-03 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 2–4 ; roi colonne du pion ou colonne adjacente, deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 2628 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-8"></a>

## KPK-04 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4808 ; 0.007 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-9"></a>

## KPK-04 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4840 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-10"></a>

## KPK-04 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4840 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-11"></a>

## KPK-04 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion b–g rangées 5–7 ; roi colonne du pion ou colonne adjacente, une ou deux rangées devant ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4808 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-12"></a>

## KPK-05 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 220 ; 0.010 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-13"></a>

## KPK-05 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 220 ; 0.011 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-14"></a>

## KPK-05 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 220 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-15"></a>

## KPK-05 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion c–f rangée 5 ; roi immédiatement devant en sixième ; pion sûr.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 220 ; 0.009 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-16"></a>

## KPK-06 — Blancs, trait Blancs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 4 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-17"></a>

## KPK-06 — Blancs, trait Noirs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 4 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-18"></a>

## KPK-06 — Noirs, trait Blancs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 4 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-19"></a>

## KPK-06 — Noirs, trait Noirs

Prédicat testé : Legal ∧ P=f4, K=f5, k=f7, f dans c–f ; gain au trait défenseur, nulle au trait attaquant.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 4 ; 0.009 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-20"></a>

## KPK-07 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.006 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-21"></a>

## KPK-07 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.008 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-22"></a>

## KPK-07 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.007 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-23"></a>

## KPK-07 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h ; défenseur au coin de promotion.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 710 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-24"></a>

## KPK-08 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **valide** ; domaine : 650 ; 0.010 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-25"></a>

## KPK-08 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Blancs. Résultat réel : **contre-exemple** ; domaine : 650 ; 0.030 s.

6 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
6K1/8/8/5k1P/8/8/8/8 b - - 0 1
```

<a id="resultat-26"></a>

## KPK-08 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **contre-exemple** ; domaine : 650 ; 0.108 s.

6 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/2K5/p7/8/8/1k6 w - - 0 1
```

<a id="resultat-27"></a>

## KPK-08 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Pion a/h rangées 5–7 ; roi b7/b8 ou g7/g8 ; pion sûr ; hors pat.

Conclusion attendue : gain des Noirs. Résultat réel : **valide** ; domaine : 650 ; 0.008 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-28"></a>

## KPK-09 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 63836 ; 0.082 s.

25472 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/8/k3P3/8/8 w - - 0 1
```

<a id="resultat-29"></a>

## KPK-09 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 94390 ; 0.038 s.

25174 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/P7/k7/8/8 b - - 0 1
```

<a id="resultat-30"></a>

## KPK-09 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 94390 ; 0.037 s.

25174 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/K7/p7/k7/8/8 w - - 0 1
```

<a id="resultat-31"></a>

## KPK-09 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : distance Chebyshev au coin de promotion ≤ nombre de poussées (double pas initial inclus) + tempo défenseur implique nulle.

Conclusion attendue : nulle (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 63836 ; 0.038 s.

25472 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/4p3/8/k7/8/8/8/K7 b - - 0 1
```

<a id="resultat-32"></a>

## KPK-10 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Blancs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8640 ; 0.025 s.

2126 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/k7/8/K7/8/P7/8/8 w - - 0 1
```

<a id="resultat-33"></a>

## KPK-10 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Blancs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8912 ; 0.008 s.

3058 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/k7/8/K7/8/P7/8/8 b - - 0 1
```

<a id="resultat-34"></a>

## KPK-10 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Noirs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8912 ; 0.018 s.

3058 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/p7/8/k7/8/K7 w - - 0 1
```

<a id="resultat-35"></a>

## KPK-10 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Contrôle négatif : opposition directe (une case entre les rois) implique gain attaquant.

Conclusion attendue : gain des Noirs (réfutation attendue). Résultat réel : **contre-exemple** ; domaine : 8640 ; 0.029 s.

2126 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/p7/8/k7/8/K7 b - - 0 1
```

<a id="resultat-36"></a>

## KPK-M01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante.

Conclusion attendue : Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante. Résultat réel : **valide** ; domaine : 97834 ; 1.307 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-37"></a>

## KPK-M01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante.

Conclusion attendue : Depuis la course au trait attaquant : il existe une poussée légale préservant gain et course, ou une promotion gagnante. Résultat réel : **valide** ; domaine : 97834 ; 1.525 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-38"></a>

## KPK-M02 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent.

Conclusion attendue : Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent. Résultat réel : **valide** ; domaine : 24060 ; 0.045 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-39"></a>

## KPK-M02 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent.

Conclusion attendue : Tous les coups légaux du roi atteignant une case clé sûre, hors pat, gagnent. Résultat réel : **valide** ; domaine : 24060 ; 0.039 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-40"></a>

## KPK-M03 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante.

Conclusion attendue : Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante. Résultat réel : **valide** ; domaine : 4 ; 6.148 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-41"></a>

## KPK-M03 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante.

Conclusion attendue : Famille KPK-06 au trait défenseur : toute réponse laisse une continuation gagnante. Résultat réel : **valide** ; domaine : 4 ; 3.607 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-42"></a>

## KPK-M04 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle.

Conclusion attendue : Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle. Résultat réel : **valide** ; domaine : 706 ; 0.263 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-43"></a>

## KPK-M04 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle.

Conclusion attendue : Nulle non terminale KPK-07 au trait défenseur : il existe un coup conservant la nulle. Résultat réel : **valide** ; domaine : 706 ; 0.339 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-44"></a>

## KPK-M05 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1).

Conclusion attendue : Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1). Résultat réel : **valide** ; domaine : 124960 ; 6.108 s.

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

Conclusion attendue : Coups préservant le gain : partition en DTM optimal (d−1) et sous-optimal (>d−1). Résultat réel : **valide** ; domaine : 124960 ; 4.307 s.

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

## MIN-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 193284 ; 0.005 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-47"></a>

## MIN-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-48"></a>

## MIN-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-49"></a>

## MIN-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Roi et fou contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 193284 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-50"></a>

## MIN-02 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 205496 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-51"></a>

## MIN-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-52"></a>

## MIN-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 223944 ; 0.003 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-53"></a>

## MIN-02 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Roi et cavalier contre roi : toutes les positions légales sont nulles.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 205496 ; 0.004 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-54"></a>

## MIN-03 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Deux fous du même camp sur la même couleur de cases contre roi : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 2577900 ; 0.017 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-55"></a>

## MIN-03 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Deux fous du même camp sur la même couleur de cases contre roi : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 3360948 ; 0.009 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-56"></a>

## MIN-03 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Deux fous du même camp sur la même couleur de cases contre roi : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 3360948 ; 0.019 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-57"></a>

## MIN-03 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Deux fous du même camp sur la même couleur de cases contre roi : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 2577900 ; 0.014 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-58"></a>

## BKP-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Mauvais fou et pion a/h ; roi défenseur au coin de promotion : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 22008 ; 0.038 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-59"></a>

## BKP-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Mauvais fou et pion a/h ; roi défenseur au coin de promotion : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 22008 ; 0.013 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-60"></a>

## BKP-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Mauvais fou et pion a/h ; roi défenseur au coin de promotion : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 22008 ; 0.044 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-61"></a>

## BKP-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Mauvais fou et pion a/h ; roi défenseur au coin de promotion : nulle.

Conclusion attendue : nulle. Résultat réel : **valide** ; domaine : 22008 ; 0.014 s.

0 position(s) dans l’ensemble fautif. 

<a id="resultat-62"></a>

## WDL-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Gagnant au trait, hors terminaux : existence d’un successeur gagnant pour le même camp.

Conclusion attendue : Gagnant au trait, hors terminaux : existence d’un successeur gagnant pour le même camp. Résultat réel : **valide** ; domaine : 82053262 ; 71.443 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 144508; KRvK : 175168; KBvK : 0; KNvK : 0; KvKQ : 0; KvKR : 0; KvKB : 0; KvKN : 0; KPvK : 124960; KvKP : 0; KQvKR : 8863768; KQvKB : 8925252; KQvKN : 8894128; KRRvK : 4162592; KRvKQ : 3090088; KRvKB : 3787160; KRvKN : 5210920; KBQvK : 7698432; KBRvK : 9366840; KBBvK : 2503608; KBNvK : 10822184; KBvKQ : 0; KBvKR : 0; KNvKQ : 0; KNvKR : 32; KvKRR : 0; KvKBQ : 0; KvKBR : 0; KvKBB : 0; KvKBN : 0; KBPvK : 8283622; KvKBP : 0. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-63"></a>

## WDL-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Gagnant au trait, hors terminaux : existence d’un successeur gagnant pour le même camp.

Conclusion attendue : Gagnant au trait, hors terminaux : existence d’un successeur gagnant pour le même camp. Résultat réel : **valide** ; domaine : 75387062 ; 50.382 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 0; KRvK : 0; KBvK : 0; KNvK : 0; KvKQ : 144508; KvKR : 175168; KvKB : 0; KvKN : 0; KPvK : 0; KvKP : 124960; KQvKR : 3090088; KQvKB : 0; KQvKN : 0; KRRvK : 0; KRvKQ : 8863768; KRvKB : 0; KRvKN : 32; KBQvK : 0; KBRvK : 0; KBBvK : 0; KBNvK : 0; KBvKQ : 8925252; KBvKR : 3787160; KNvKQ : 8894128; KNvKR : 5210920; KvKRR : 0; KvKBQ : 7698432; KvKBR : 9366840; KvKBB : 0; KvKBN : 10822184; KBPvK : 0; KvKBP : 8283622. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-64"></a>

## WDL-02 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Nulle non terminale : existence d’un successeur nul.

Conclusion attendue : Nulle non terminale : existence d’un successeur nul. Résultat réel : **valide** ; domaine : 50789950 ; 16.916 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 0; KRvK : 0; KBvK : 0; KNvK : 0; KvKQ : 22176; KvKR : 22176; KvKB : 0; KvKN : 0; KPvK : 38364; KvKP : 70402; KQvKR : 71704; KQvKB : 27356; KQvKN : 58480; KRRvK : 0; KRvKQ : 627960; KRvKB : 6993568; KRvKN : 5569800; KBQvK : 0; KBRvK : 0; KBBvK : 2578420; KBNvK : 53320; KBvKQ : 2735036; KBvKR : 11450480; KNvKQ : 2446520; KNvKR : 11170376; KvKRR : 0; KvKBQ : 1166160; KvKBR : 1166160; KvKBB : 0; KvKBN : 2459528; KBPvK : 349608; KvKBP : 1712356. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-65"></a>

## WDL-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Nulle non terminale : existence d’un successeur nul.

Conclusion attendue : Nulle non terminale : existence d’un successeur nul. Résultat réel : **valide** ; domaine : 52217578 ; 14.565 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 22176; KRvK : 22176; KBvK : 0; KNvK : 0; KvKQ : 0; KvKR : 0; KvKB : 0; KvKN : 0; KPvK : 70402; KvKP : 38364; KQvKR : 627960; KQvKB : 2735036; KQvKN : 2446520; KRRvK : 0; KRvKQ : 71704; KRvKB : 11450480; KRvKN : 11170376; KBQvK : 1166160; KBRvK : 1166160; KBBvK : 4006048; KBNvK : 2459528; KBvKQ : 27356; KBvKR : 6993568; KNvKQ : 58480; KNvKR : 5569800; KvKRR : 0; KvKBQ : 0; KvKBR : 0; KvKBB : 0; KvKBN : 53320; KBPvK : 1712356; KvKBP : 349608. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-66"></a>

## WDL-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Nulle non terminale : existence d’un successeur nul.

Conclusion attendue : Nulle non terminale : existence d’un successeur nul. Résultat réel : **valide** ; domaine : 50789950 ; 13.340 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 0; KRvK : 0; KBvK : 0; KNvK : 0; KvKQ : 22176; KvKR : 22176; KvKB : 0; KvKN : 0; KPvK : 38364; KvKP : 70402; KQvKR : 71704; KQvKB : 27356; KQvKN : 58480; KRRvK : 0; KRvKQ : 627960; KRvKB : 6993568; KRvKN : 5569800; KBQvK : 0; KBRvK : 0; KBBvK : 2578420; KBNvK : 53320; KBvKQ : 2735036; KBvKR : 11450480; KNvKQ : 2446520; KNvKR : 11170376; KvKRR : 0; KvKBQ : 1166160; KvKBR : 1166160; KvKBB : 0; KvKBN : 2459528; KBPvK : 349608; KvKBP : 1712356. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-67"></a>

## WDL-02 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Nulle non terminale : existence d’un successeur nul.

Conclusion attendue : Nulle non terminale : existence d’un successeur nul. Résultat réel : **valide** ; domaine : 52217578 ; 10.056 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 22176; KRvK : 22176; KBvK : 0; KNvK : 0; KvKQ : 0; KvKR : 0; KvKB : 0; KvKN : 0; KPvK : 70402; KvKP : 38364; KQvKR : 627960; KQvKB : 2735036; KQvKN : 2446520; KRRvK : 0; KRvKQ : 71704; KRvKB : 11450480; KRvKN : 11170376; KBQvK : 1166160; KBRvK : 1166160; KBBvK : 4006048; KBNvK : 2459528; KBvKQ : 27356; KBvKR : 6993568; KNvKQ : 58480; KNvKR : 5569800; KvKRR : 0; KvKBQ : 0; KvKBR : 0; KvKBB : 0; KvKBN : 53320; KBPvK : 1712356; KvKBP : 349608. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-68"></a>

## DTM-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Gagnant au trait : existence d’un coup de distance d−1 ; aucun coup gagnant plus court.

Conclusion attendue : Gagnant au trait : existence d’un coup de distance d−1 ; aucun coup gagnant plus court. Résultat réel : **valide** ; domaine : 82053262 ; 1503.393 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 144508; KRvK : 175168; KBvK : 0; KNvK : 0; KvKQ : 0; KvKR : 0; KvKB : 0; KvKN : 0; KPvK : 124960; KvKP : 0; KQvKR : 8863768; KQvKB : 8925252; KQvKN : 8894128; KRRvK : 4162592; KRvKQ : 3090088; KRvKB : 3787160; KRvKN : 5210920; KBQvK : 7698432; KBRvK : 9366840; KBBvK : 2503608; KBNvK : 10822184; KBvKQ : 0; KBvKR : 0; KNvKQ : 0; KNvKR : 32; KvKRR : 0; KvKBQ : 0; KvKBR : 0; KvKBB : 0; KvKBN : 0; KBPvK : 8283622; KvKBP : 0. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-69"></a>

## DTM-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Gagnant au trait : existence d’un coup de distance d−1 ; aucun coup gagnant plus court.

Conclusion attendue : Gagnant au trait : existence d’un coup de distance d−1 ; aucun coup gagnant plus court. Résultat réel : **contre-exemple** ; domaine : 75387062 ; 1221.940 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 0; KRvK : 0; KBvK : 0; KNvK : 0; KvKQ : 144508; KvKR : 175168; KvKB : 0; KvKN : 0; KPvK : 0; KvKP : 124960; KQvKR : 3090088; KQvKB : 0; KQvKN : 0; KRRvK : 0; KRvKQ : 8863768; KRvKB : 0; KRvKN : 32; KBQvK : 0; KBRvK : 0; KBBvK : 0; KBNvK : 0; KBvKQ : 8925252; KBvKR : 3787160; KNvKQ : 8894128; KNvKR : 5210920; KvKRR : 0; KvKBQ : 7698432; KvKBR : 9366840; KvKBB : 0; KvKBN : 10822184; KBPvK : 0; KvKBP : 8283622. 6 position(s) dans l’ensemble fautif. 

Témoin de violation.

```chess
8/8/8/8/2b5/8/2K1p3/k7 b - - 0 1
```

<a id="resultat-70"></a>

## DTM-02 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Perdant au trait hors mat : tous les successeurs ont distance ≤d−1 ; au moins un atteint d−1.

Conclusion attendue : Perdant au trait hors mat : tous les successeurs ont distance ≤d−1 ; au moins un atteint d−1. Résultat réel : **valide** ; domaine : 82476888 ; 711.383 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 200532; KRvK : 201484; KBvK : 0; KNvK : 0; KvKQ : 0; KvKR : 0; KvKB : 0; KvKN : 0; KPvK : 97604; KvKP : 0; KQvKR : 7051708; KQvKB : 9083796; KQvKN : 10071940; KRRvK : 6738320; KRvKQ : 14688; KRvKB : 375360; KRvKN : 1355472; KBQvK : 12313824; KBRvK : 12442584; KBBvK : 2812488; KBNvK : 11187704; KBvKQ : 0; KBvKR : 0; KNvKQ : 0; KNvKR : 0; KvKRR : 0; KvKBQ : 0; KvKBR : 0; KvKBB : 0; KvKBN : 0; KBPvK : 8529384; KvKBP : 0. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-71"></a>

## DTM-02 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Perdant au trait hors mat : tous les successeurs ont distance ≤d−1 ; au moins un atteint d−1.

Conclusion attendue : Perdant au trait hors mat : tous les successeurs ont distance ≤d−1 ; au moins un atteint d−1. Résultat réel : **valide** ; domaine : 72926080 ; 640.195 s.

Domaine : union disjointe des matériels de la fermeture du catalogue. KvK : 0; KQvK : 0; KRvK : 0; KBvK : 0; KNvK : 0; KvKQ : 200532; KvKR : 201484; KvKB : 0; KvKN : 0; KPvK : 0; KvKP : 97604; KQvKR : 14688; KQvKB : 0; KQvKN : 0; KRRvK : 0; KRvKQ : 7051708; KRvKB : 0; KRvKN : 0; KBQvK : 0; KBRvK : 0; KBBvK : 0; KBNvK : 0; KBvKQ : 9083796; KBvKR : 375360; KNvKQ : 10071940; KNvKR : 1355472; KvKRR : 0; KvKBQ : 12313824; KvKBR : 12442584; KvKBB : 0; KvKBN : 11187704; KBPvK : 0; KvKBP : 8529384. 0 position(s) dans l’ensemble fautif. 

<a id="resultat-72"></a>

## KQK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 144508 ; 0.074 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 19 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/4k3/8/8/8/1Q6/K7 w - - 0 1
```

<a id="resultat-73"></a>

## KQK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 200896 ; 0.070 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 20 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4k3/8/8/1Q6/K7 b - - 0 1
```

<a id="resultat-74"></a>

## KQK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 200896 ; 0.073 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 20 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4K3/8/8/1q6/k7 w - - 0 1
```

<a id="resultat-75"></a>

## KQK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 10 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 144508 ; 0.070 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 19 demi-coups, soit 10 coups du gagnant ; borne annoncée : 10. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
k7/1q6/8/8/8/4K3/8/8 b - - 0 1
```

<a id="resultat-76"></a>

## KRK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 175168 ; 0.102 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 31 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4k3/8/2R5/8/K7 w - - 0 1
```

<a id="resultat-77"></a>

## KRK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 201700 ; 0.112 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/8/4k3/8/4R3/K7 b - - 0 1
```

<a id="resultat-78"></a>

## KRK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 201700 ; 0.108 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
k7/4r3/8/4K3/8/8/8/8 w - - 0 1
```

<a id="resultat-79"></a>

## KRK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 16 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 175168 ; 0.083 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 31 demi-coups, soit 16 coups du gagnant ; borne annoncée : 16. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4K3/8/2r5/8/k7 b - - 0 1
```

<a id="resultat-80"></a>

## KBBK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 2503608 ; 2.958 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 37 demi-coups, soit 19 coups du gagnant ; borne annoncée : 19. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/4B3/8/8/8/4k3/4B3/K7 w - - 0 1
```

<a id="resultat-81"></a>

## KBBK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 2814040 ; 2.648 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 38 demi-coups, soit 19 coups du gagnant ; borne annoncée : 19. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/4B3/8/4k3/8/8/4B3/K7 b - - 0 1
```

<a id="resultat-82"></a>

## KBBK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 2814040 ; 2.683 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 38 demi-coups, soit 19 coups du gagnant ; borne annoncée : 19. Mat à zéro.

<a id="resultat-83"></a>

## KBBK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 19 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 2503608 ; 2.721 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 37 demi-coups, soit 19 coups du gagnant ; borne annoncée : 19. Mat à zéro.

<a id="resultat-84"></a>

## KBNK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 10822184 ; 6.423 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 65 demi-coups, soit 33 coups du gagnant ; borne annoncée : 33. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
N7/8/8/8/8/4k3/4B3/K7 w - - 0 1
```

<a id="resultat-85"></a>

## KBNK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 11188168 ; 4.575 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 66 demi-coups, soit 33 coups du gagnant ; borne annoncée : 33. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
N7/8/8/k7/8/B7/8/K7 b - - 0 1
```

<a id="resultat-86"></a>

## KBNK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 11188168 ; 0.032 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 66 demi-coups, soit 33 coups du gagnant ; borne annoncée : 33. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
n7/8/8/K7/8/b7/8/k7 w - - 0 1
```

<a id="resultat-87"></a>

## KBNK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 33 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 10822184 ; 4.708 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 65 demi-coups, soit 33 coups du gagnant ; borne annoncée : 33. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
n7/8/8/8/8/4K3/4b3/k7 b - - 0 1
```

<a id="resultat-88"></a>

## KRRK-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 4162592 ; 0.460 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 13 demi-coups, soit 7 coups du gagnant ; borne annoncée : 7. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/R7/8/4k3/8/R7/8/K7 w - - 0 1
```

<a id="resultat-89"></a>

## KRRK-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **contre-exemple** ; domaine : 6810712 ; 1.445 s.

879496 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 7. Mat à zéro.

Témoin de violation.

```chess
R7/K7/8/8/8/8/R7/k7 b - - 0 1
```

<a id="resultat-90"></a>

## KRRK-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **contre-exemple** ; domaine : 6810712 ; 1.463 s.

879496 position(s) dans l’ensemble fautif. Maximum exhaustif : 32 demi-coups, soit 16 coups du gagnant ; borne annoncée : 7. Mat à zéro.

<a id="resultat-91"></a>

## KRRK-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 7 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 4162592 ; 0.382 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 13 demi-coups, soit 7 coups du gagnant ; borne annoncée : 7. Mat à zéro.

<a id="resultat-92"></a>

## KQKR-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8863768 ; 9.987 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 69 demi-coups, soit 35 coups du gagnant ; borne annoncée : 35. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/K5r1/Q7/4k3/8/8/8/8 w - - 0 1
```

<a id="resultat-93"></a>

## KQKR-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 7062680 ; 4.928 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 70 demi-coups, soit 35 coups du gagnant ; borne annoncée : 35. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/K7/Q7/4k3/8/8/8/6r1 b - - 0 1
```

<a id="resultat-94"></a>

## KQKR-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 7062680 ; 0.615 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 70 demi-coups, soit 35 coups du gagnant ; borne annoncée : 35. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/k7/q7/4K3/8/8/8/6R1 w - - 0 1
```

<a id="resultat-95"></a>

## KQKR-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 35 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8863768 ; 5.274 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 69 demi-coups, soit 35 coups du gagnant ; borne annoncée : 35. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/k5R1/q7/4K3/8/8/8/8 b - - 0 1
```

<a id="resultat-96"></a>

## KQKB-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8925252 ; 6.708 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 33 demi-coups, soit 17 coups du gagnant ; borne annoncée : 17. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/6Q1/8/4b3/3k4/8/8/K7 w - - 0 1
```

<a id="resultat-97"></a>

## KQKB-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 9097332 ; 4.684 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 34 demi-coups, soit 17 coups du gagnant ; borne annoncée : 17. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/2b3Q1/8/8/3k4/8/8/K7 b - - 0 1
```

<a id="resultat-98"></a>

## KQKB-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 9097332 ; 0.033 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 34 demi-coups, soit 17 coups du gagnant ; borne annoncée : 17. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
7k/B7/8/4K3/8/8/8/q7 w - - 0 1
```

<a id="resultat-99"></a>

## KQKB-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 17 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8925252 ; 3.282 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 33 demi-coups, soit 17 coups du gagnant ; borne annoncée : 17. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
7k/8/8/4K3/3B4/8/8/q7 b - - 0 1
```

<a id="resultat-100"></a>

## KQKN-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8894128 ; 3.686 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 41 demi-coups, soit 21 coups du gagnant ; borne annoncée : 21. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/8/8/1nk5/Q7/K7 w - - 0 1
```

<a id="resultat-101"></a>

## KQKN-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 10088688 ; 5.401 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 42 demi-coups, soit 21 coups du gagnant ; borne annoncée : 21. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/n7/8/2k5/Q7/K7 b - - 0 1
```

<a id="resultat-102"></a>

## KQKN-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 10088688 ; 0.026 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 42 demi-coups, soit 21 coups du gagnant ; borne annoncée : 21. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/4N3/8/4K3/6q1/6k1 w - - 0 1
```

<a id="resultat-103"></a>

## KQKN-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 21 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 8894128 ; 9.719 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 41 demi-coups, soit 21 coups du gagnant ; borne annoncée : 21. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/kq6/2N5/2K5/8/8/8/8 b - - 0 1
```

<a id="resultat-104"></a>

## KRKN-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 5210920 ; 4.684 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 79 demi-coups, soit 40 coups du gagnant ; borne annoncée : 40. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/5R2/8/8/k7/4K3/8/3n4 w - - 0 1
```

<a id="resultat-105"></a>

## KRKN-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 1364800 ; 2.415 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 80 demi-coups, soit 40 coups du gagnant ; borne annoncée : 40. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/5R2/8/8/k7/4K3/5n2/8 b - - 0 1
```

<a id="resultat-106"></a>

## KRKN-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 1364800 ; 0.037 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 80 demi-coups, soit 40 coups du gagnant ; borne annoncée : 40. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/5N2/4k3/K7/8/8/5r2/8 w - - 0 1
```

<a id="resultat-107"></a>

## KRKN-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 40 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 5210920 ; 3.878 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 79 demi-coups, soit 40 coups du gagnant ; borne annoncée : 40. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
3N4/8/4k3/K7/8/8/5r2/8 b - - 0 1
```

<a id="resultat-108"></a>

## KRKB-01 — Blancs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 3787160 ; 1.830 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 57 demi-coups, soit 29 coups du gagnant ; borne annoncée : 29. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/R7/K7/8/b7/8/k7 w - - 0 1
```

<a id="resultat-109"></a>

## KRKB-01 — Blancs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 381888 ; 0.784 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 58 demi-coups, soit 29 coups du gagnant ; borne annoncée : 29. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/8/8/6R1/4K3/8/1b4k1 b - - 0 1
```

<a id="resultat-110"></a>

## KRKB-01 — Noirs, trait Blancs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 381888 ; 0.030 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 58 demi-coups, soit 29 coups du gagnant ; borne annoncée : 29. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/K2r4/8/2k5/8/8/B7/8 w - - 0 1
```

<a id="resultat-111"></a>

## KRKB-01 — Noirs, trait Noirs

Prédicat testé : Legal ∧ Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK).

Conclusion attendue : Positions gagnantes du camp nommé ; maximum (d+1)/2 = 29 coups ; borne supérieure et atteinte (fous opposés pour KBBK). Résultat réel : **valide** ; domaine : 3787160 ; 1.722 s.

0 position(s) dans l’ensemble fautif. Maximum exhaustif : 57 demi-coups, soit 29 coups du gagnant ; borne annoncée : 29. Mat à zéro.

Exemple (distinct d’un contre-exemple).

```chess
8/8/r7/k7/8/B7/8/K7 b - - 0 1
```
