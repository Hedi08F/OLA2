
# Opgave 2.4 – Prognoser fra DI og Nationalbanken


library(dkstat)
library(dplyr)


# Hent forbrugsdata

# Faktiske værdier fra NKHC1.
# Enhed: mio. kr., 2020-priser, kædede værdier,
# sæsonkorrigeret.

# Hent metadata for NKHC1
forbrug_meta <- dkstat::dst_meta(
  "NKHC1",
  lang = "da"
)

# Vælg samme forbrugsserie som i modellen
forbrug_filters <- list(
  FORBRUGSART = "Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*"
)

# Hent data fra Statistikbanken
forbrug <- dkstat::dst_get_data(
  "NKHC1",
  query = forbrug_filters,
  lang = "da"
)

# Kontroller de seneste observationer
tail(forbrug, 10)



# 1. Beregn 2026K3 i mio. kr. ud fra vores predictioner


# Faktisk forbrug i 2025K3, mio. kr.
q3_2025 <- 276096

# Predictioner fra opgave 2.2
# DI = -0,27 pct.
# DST = -0,80 pct.
q3_DI  <- q3_2025 * (1 - 0.27 / 100)
q3_DST <- q3_2025 * (1 - 0.80 / 100)

q3_DI
q3_DST



# 2. Beregn forbruget i de første tre kvartaler af 2026


# Faktiske værdier, mio. kr.
q1_2026 <- 280766
q2_2026 <- 280812

tre_kvartaler_DI  <- q1_2026 + q2_2026 + q3_DI
tre_kvartaler_DST <- q1_2026 + q2_2026 + q3_DST

tre_kvartaler_DI
tre_kvartaler_DST



# 3. Beregn hele 2026 ud fra Nationalbankens prognose


# Faktiske kvartaler i 2025, mio. kr.
q1_2025 <- 272608
q2_2025 <- 273294
q4_2025 <- 277441

# Samlet forbrug i 2025
år_2025 <- q1_2025 + q2_2025 + q3_2025 + q4_2025
år_2025

# Nationalbanken forventer 1,8 pct. realvækst i 2026
år_2026_NB <- år_2025 * 1.018
år_2026_NB


# 4. Beregn det implicitte forbrug i 2026K4


q4_DI  <- år_2026_NB - tre_kvartaler_DI
q4_DST <- år_2026_NB - tre_kvartaler_DST

q4_DI
q4_DST



# 5. Beregn væksten i 2026K4


# År-til-år:
# 2026K4 sammenlignet med 2025K4
q4_yoy_DI  <- (q4_DI / q4_2025 - 1) * 100
q4_yoy_DST <- (q4_DST / q4_2025 - 1) * 100

q4_yoy_DI
q4_yoy_DST

# Kvartal-til-kvartal:
# 2026K4 sammenlignet med 2026K3
q4_qoq_DI  <- (q4_DI / q3_DI - 1) * 100
q4_qoq_DST <- (q4_DST / q3_DST - 1) * 100

q4_qoq_DI
q4_qoq_DST


# 6. Historisk kontrol af Q4


# Lav år og kvartalsnummer ud fra datoen
historik <- forbrug %>%
  mutate(
    år = as.integer(format(TID, "%Y")),
    kvartal = ((as.integer(format(TID, "%m")) - 1) / 3) + 1
  ) %>%
  filter(
    år >= 2015,
    år <= 2025
  )

# Find Q3 og Q4 for hvert år
historik_q4 <- historik %>%
  group_by(år) %>%
  summarise(
    q3 = value[kvartal == 3],
    q4 = value[kvartal == 4]
  ) %>%
  arrange(år) %>%
  mutate(
    q3_q4_pct = (q4 / q3 - 1) * 100,
    q4_yoy_pct = (q4 / lag(q4) - 1) * 100
  )

historik_q4

# Opsummer den historiske udvikling
historik_summary <- historik_q4 %>%
  summarise(
    min_q3_q4 = min(q3_q4_pct),
    max_q3_q4 = max(q3_q4_pct),
    avg_q3_q4 = mean(q3_q4_pct),
    min_q4_yoy = min(q4_yoy_pct, na.rm = TRUE),
    max_q4_yoy = max(q4_yoy_pct, na.rm = TRUE),
    avg_q4_yoy = mean(q4_yoy_pct, na.rm = TRUE)
  )

historik_summary