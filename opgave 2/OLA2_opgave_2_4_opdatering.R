# OLA2 – Opgave 2.4: Opdatering i december 2026
#
# Spørgsmål: Hvor meget skal privatforbruget vokse i 2026K4,
# hvis prognosen på 1,8 % for hele 2026 skal holde?
# DI (maj 2026) og Nationalbanken (sept. 2026) forventer begge 1,8 %.
# Resultatet er den NØDVENDIGE vækst (et scenarie), ikke en forudsigelse.

library(dkstat)
library(dplyr)


# 1. Hent privatforbruget 
# Samme forbrugsbegreb som i prognoserne: privatforbrug,
# 2020-priser, kædede værdier, sæsonkorrigeret.

privat <- dst_get_data(table = "NKHC1", lang = "da",
                       query = list(FORBRUGSART = "Privatforbrug",
                                    PRISENHED = "2020-priser, kædede værdier",
                                    SÆSON = "Sæsonkorrigeret",
                                    Tid = "*"))

# Lav kolonner med år og kvartal (1-4).
privat <- privat %>%
  mutate(aar = as.integer(format(TID, "%Y")),
         kvartal = (as.integer(format(TID, "%m")) - 1) %/% 3 + 1)


# 2. De kvartaler vi skal bruge 

forbrug_2025 <- privat %>% filter(aar == 2025)   # 4 kvartaler
forbrug_2026 <- privat %>% filter(aar == 2026)   # 2026K1-K3

nrow(forbrug_2025)   # skal være 4
nrow(forbrug_2026)   # skal være 3

aar_2025 <- sum(forbrug_2025$value)              # hele 2025 (mio. kr.)
k1_k3_2026 <- sum(forbrug_2026$value)            # 2026K1-K3 (mio. kr.)
k3_2026 <- forbrug_2026$value[forbrug_2026$kvartal == 3]
k4_2025 <- forbrug_2025$value[forbrug_2025$kvartal == 4]


# 3. Kontrol: giver de fire kvartaler årstallet?
# Vi sammenligner med DST's årlige nationalregnskab (NAN1).
# NAN1 er i mia. kr., så vi ganger med 1000 for at få mio. kr.

nan1 <- dst_get_data(table = "NAN1", lang = "da",
                     query = list(TRANSAKT = "P.31 Privatforbrug",
                                  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
                                  Tid = "2025"))

aar_2025_nan1 <- nan1$value * 1000

afvigelse_pct <- (aar_2025 / aar_2025_nan1 - 1) * 100

kontrol_sum <- data.frame(sum_af_kvartaler = aar_2025,
                          aarstal_nan1 = aar_2025_nan1,
                          afvigelse_pct = afvigelse_pct)
kontrol_sum


# 4. Nødvendigt forbrug i 2026K4 

prognose <- 1.8                                  # pct.

aar_2026_prognose <- aar_2025 * (1 + prognose / 100)
k4_noedvendig <- aar_2026_prognose - k1_k3_2026

# Vækst i forhold til 2026K3 (kvartal til kvartal)
vaekst_k3_k4 <- (k4_noedvendig / k3_2026 - 1) * 100

# Vækst i forhold til 2025K4 (år til år)
vaekst_aar <- (k4_noedvendig / k4_2025 - 1) * 100

# Hvor meget er forbruget allerede vokset i 2026K1-K3?
vaekst_hidtil <- (k1_k3_2026 / sum(forbrug_2025$value[1:3]) - 1) * 100

krav_k4 <- data.frame(vaekst_k3_k4, vaekst_aar, vaekst_hidtil)
round(krav_k4, 2)


# 5. Historisk sammenligning: vækst fra K3 til K4, 2015-2025

historik_k4 <- privat %>%
  filter(aar >= 2015, aar <= 2025, kvartal %in% c(3, 4)) %>%
  group_by(aar) %>%
  summarise(vaekst_k3_k4 = (value[kvartal == 4] / value[kvartal == 3] - 1) * 100)

historik_k4

# Laveste, gennemsnitlige og højeste vækst
summary(historik_k4$vaekst_k3_k4)