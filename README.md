# OLA2 – Opgave 2.1

Formålet er at undersøge, om DI's forbrugertillidsindikator
fortsat har en stærkere sammenhæng med forbrugsvæksten end
Danmarks Statistiks officielle forbrugertillidsindikator.

## Data

Data hentes direkte fra Danmarks Statistik via `dkstat`.

- FORV1: månedlige forbrugerforventninger
- NKHC1: kvartalsvise forbrugsdata

## DI-FTI

DI-FTI beregnes som gennemsnittet af:

- F2: familiens økonomiske situation i dag
- F4: Danmarks økonomiske situation i dag
- F9: køb af større forbrugsgoder nu
- F10: køb af større forbrugsgoder de næste 12 måneder

## Analyse

Vi sammenligner:

1. 2000K1–2016K2 – kontrol mod Baum (2016)
2. 2000K1–2026K2 – opdateret analyse

Vi sammenligner DI-FTI og DST-FTI ved hjælp af:

- korrelation
- simpel lineær regression
- R²

## Hovedresultat

DI-FTI har fortsat en højere korrelation og forklaringsgrad
end DST-FTI i den opdaterede analyse, men sammenhængen er
svagere end i den historiske periode.

## Pakker

Koden anvender:

- dkstat
- dplyr
- tidyr