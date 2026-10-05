# Opgave 2.4 – Prognoser fra DI og Nationalbanken
#
# VIGTIGT: Kør først opgave 2.1 og opgave 2.2.
# Denne fil bruger prediction_di_2026K3 og prediction_dst_2026K3
# fra opgave 2.2, så tallene altid passer sammen.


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


# Hent de faktiske kvartalsværdier direkte fra data (mio. kr.)
# I stedet for at skrive tallene ind i hånden.

hent <- function(dato) forbrug$value[forbrug$TID == as.Date(dato)]

q1_2025 <- hent("2025-01-01")
q2_2025 <- hent("2025-04-01")
q3_2025 <- hent("2025-07-01")
q4_2025 <- hent("2025-10-01")
q1_2026 <- hent("2026-01-01")
q2_2026 <- hent("2026-04-01")

# Kontrol: alle seks skal have en værdi
c(q1_2025, q2_2025, q3_2025, q4_2025, q1_2026, q2_2026)



# 1. Beregn 2026K3 i mio. kr. ud fra vores predictioner


# Predictionerne hentes direkte fra modellerne i opgave 2.2
pred_DI  <- unname(prediction_di_2026K3)
pred_DST <- unname(prediction_dst_2026K3)

pred_DI
pred_DST

q3_DI  <- q3_2025 * (1 + pred_DI / 100)
q3_DST <- q3_2025 * (1 + pred_DST / 100)

q3_DI
q3_DST



# 2. Beregn forbruget i de første tre kvartaler af 2026


tre_kvartaler_DI  <- q1_2026 + q2_2026 + q3_DI
tre_kvartaler_DST <- q1_2026 + q2_2026 + q3_DST

tre_kvartaler_DI
tre_kvartaler_DST



# 3. Beregn hele 2026 ud fra Nationalbankens prognose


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

q4_qoq_DI    # forventet ca. 2,5
q4_qoq_DST   # forventet ca. 3,5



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
