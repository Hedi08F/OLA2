# OLA 2 – Dataanalyse

Koden til rapporten *OLA 2 – Dataanalyse*. Hver opgave har sin egen mappe, og figurerne laves i separate scripts.

## Mapper og filer

- `00_kør_alle.R`: kører alle scripts i den rigtige rækkefølge og viser OK eller FEJL for hvert script. Til sidst gemmes de anvendte DST-data i mappen `raadata`.
- `opgave 1`: boligerne fra OLA 1 koblet med indbyggertal fra POSTNR1 (`OLA2_opgave_1.R` og `OLA2_opgave_1_figur.R`).
- `opgave 2`: DI's og DST's forbrugertillidsindikator og forudsigelse af forbruget.
  - `OLA2_opgave_2_1.R`: opdatering af DI-FTI. `OLA2_opgave_2_1_afproevning.R` afprøver andre datavalg.
  - `OLA2_opgave_2_2.R`: modellerne og forudsigelsen af 2026K4. `OLA2_opgave_2_2_validering.R` efterprøver forudsigelsen af 2026K3.
  - `OLA2_opgave_2_2_følsomhed_2007.R`: samme modeller på perioden 2007K1–2026K3.
  - `OLA2_opgave_2_4_opdatering.R`: sammenligning med DI's og Nationalbankens prognoser.
- `opgave 3`: estimerede værdier, residualer, RSS, TSS og R² (`OLA2_opgave_3_1.R` til `OLA2_opgave_3_4.R`).
- `opgave 4`: forbrugertilliden over tid, underspørgsmål F9, forbrugsgrupper og 30 regressioner (`OLA2-opgave-4-1.R`, `OLA2-opgave-4-2.R`, `OLA2_opgave_4_3.R`, `OLA2_opgave_4_4.R`).
- `opgave 5`: realvækst i ni europæiske lande fra Eurostat (`OLA2_opgave_5.R`).
- Filer, der ender på `_figur.R` eller `_figurer.R`, laver figurerne i rapporten og gemmer dem som PNG.

## Data

- Danmarks Statistik: POSTNR1, FORV1, NKHC1, NAN1 og NKHC021, hentet med R-pakken `dkstat` i december 2026.
- Eurostat: `namq_10_gdp`, hentet med R-pakken `eurostat`.
- `boligsiden.csv` fra OLA 1.

Rådata fra POSTNR1 og Eurostat gemmes som `.rds` første gang og genbruges derefter. De øvrige DST-tabeller hentes ved hver kørsel. Mappen `raadata` indeholder de DST-data, der blev brugt til rapporten, med hentedato i filnavnet. Da DST løbende reviderer nationalregnskabet, kan en ny kørsel give lidt andre tal end i rapporten.

## Sådan kører du koden

1. Installer pakkerne, hvis de mangler:

    install.packages(c("dkstat", "eurostat", "dplyr", "tidyr", "ggplot2", "tidyverse"))

2. Vælg Session → Restart R i RStudio.
3. Sæt arbejdsmappen til projektmappen, fx `setwd("C:/Users/45715/DALProject/OLA2")`.
4. Kør `00_kør_alle.R`.

Brug Ctrl + Shift + O i RStudio for at se oversigten over afsnittene i hvert script.
