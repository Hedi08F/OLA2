# OLA2 – Opgave 2.2 (supplement): Efterprøvning af forudsigelsen fra oktober
#
# I oktober 2026 forudsagde vi den årlige realvækst i 2026K3 med modeller
# estimeret på data til og med 2026K2. Danmarks Statistik offentliggjorde
# 2026K3 den 20. november 2026. Her sammenligner vi med den faktiske vækst.
# Oktobertallene er skrevet ind, fordi DST siden har revideret data.

library(dplyr)

if (!exists("hush_raw")) source("OLA2_opgave_2_1.R", encoding = "UTF-8")


# 1. Forudsigelserne fra oktober 2026 

oktober <- data.frame(
  model        = c("DI-FTI", "DST-FTI"),
  forudsigelse = c(-0.2394, -0.7358),
  nedre        = c(-4.62, -5.53),
  oevre        = c(4.14, 4.06))


# 2. Faktisk årlig realvækst i 2026K3
# Samme serie som Y: husholdningernes forbrugsudgifter, 2020-priser,
# kædede værdier, sæsonkorrigeret. 2026K3 sammenlignes med 2025K3.

aar_md <- format(hush_raw$TID, "%Y-%m")
c_2026k3 <- hush_raw$value[aar_md == "2026-07"]
c_2025k3 <- hush_raw$value[aar_md == "2025-07"]
stopifnot(length(c_2026k3) == 1, length(c_2025k3) == 1)

faktisk_k3 <- (c_2026k3 / c_2025k3 - 1) * 100
faktisk_k3


# 3. Forudsigelsesfejl 
# Fejl = faktisk - forudsagt. Positiv fejl: modellen undervurderede væksten.

validering <- oktober %>%
  mutate(faktisk = faktisk_k3,
         fejl = faktisk - forudsigelse,
         inden_for_interval = faktisk >= nedre & faktisk <= oevre)
validering
