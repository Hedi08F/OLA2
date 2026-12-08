# OLA2 – Opgave 4.3: Forbruget fordelt på forbrugsgrupper
#
# Spørgsmål i opgaven:
#   a) Hvad brugte danskerne flest penge på i 2022?
#   b) Hvilken gruppe steg mest fra 2020 til 2023?
# Bagefter opdaterer vi b) med de nyeste data.
#
# Vi bruger NKHC021, som har 15 forbrugsgrupper og de nyeste kvartaler.

library(dkstat)
library(dplyr)


# 1. Hent data 

hent_nkhc021 <- function(prisenhed, saeson) {
  x <- dst_get_data(table = "NKHC021", lang = "da",
    query = list(FORMAAAL = "*", PRISENHED = prisenhed, SÆSON = saeson, Tid = "*"))
  names(x) <- c("formaal", "prisenhed", "saeson", "tid", "vaerdi")
  x %>%
    filter(formaal != "CPT I alt", !is.na(vaerdi)) %>%
    # Obs: tid er dato-tid i dansk tid. as.Date() ville flytte 1. januar til 31. december.
    mutate(aar = as.integer(format(tid, "%Y")),
           kvartal = (as.integer(format(tid, "%m")) - 1) %/% 3 + 1)
}

# Løbende priser, ikke sæsonkorrigeret: kroner, der faktisk er brugt
kr_data <- hent_nkhc021("Løbende priser", "Ikke sæsonkorrigeret")

# 2020-priser, kædede værdier, sæsonkorrigeret: den reale udvikling
real_data <- hent_nkhc021("2020-priser, kædede værdier", "Sæsonkorrigeret")

# Kontrol: 15 grupper, ingen dubletter, og hvilket kvartal er det seneste?
length(unique(real_data$formaal))                      # skal være 15
anyDuplicated(real_data[, c("formaal", "tid")])        # skal være 0
seneste <- max(real_data$tid)
seneste
seneste_aar <- as.integer(format(seneste, "%Y"))
seneste_kvartal <- (as.integer(format(seneste, "%m")) - 1) %/% 3 + 1


# 2. a) Største forbrugsgruppe i 2022 (løbende priser) 
# I løbende priser må kvartalerne lægges sammen til et år.

stoerst_2022 <- kr_data %>%
  filter(aar == 2022) %>%
  group_by(formaal) %>%
  summarise(antal_kvartaler = n(), mio_kr = sum(vaerdi), .groups = "drop") %>%
  arrange(desc(mio_kr))

stopifnot(all(stoerst_2022$antal_kvartaler == 4))
stoerst_2022


# 3. b) Største stigning 2020-2023 (opgavens periode) 
# Kædede værdier må ikke lægges sammen på tværs, så vi bruger
# gennemsnittet af de fire kvartaler i hvert år.

aarsgennemsnit <- function(data, aarstal, kvartaler = 1:4) {
  data %>%
    filter(aar == aarstal, kvartal %in% kvartaler) %>%
    group_by(formaal) %>%
    summarise(antal = n(), niveau = mean(vaerdi), .groups = "drop")
}

vaekst_mellem <- function(fra, til, kvartaler = 1:4) {
  start <- aarsgennemsnit(real_data, fra, kvartaler)
  slut  <- aarsgennemsnit(real_data, til, kvartaler)
  stopifnot(all(start$antal == length(kvartaler)), all(slut$antal == length(kvartaler)))
  inner_join(start, slut, by = "formaal", suffix = c("_fra", "_til")) %>%
    mutate(vaekst_pct = (niveau_til / niveau_fra - 1) * 100) %>%
    select(formaal, vaekst_pct) %>%
    arrange(desc(vaekst_pct))
}

vaekst_2020_2023 <- vaekst_mellem(2020, 2023)
vaekst_2020_2023


# 4. Opdatering med de nyeste data 
# Seneste hele år
vaekst_2020_2025 <- vaekst_mellem(2020, 2025)
vaekst_2020_2025

# 2026 er ikke et helt år. Vi sammenligner derfor de samme kvartaler
# i 2020 og 2026 (fx K1-K3), så perioderne er lige lange.
kvartaler_2026 <- 1:seneste_kvartal
vaekst_2020_2026 <- vaekst_mellem(2020, seneste_aar, kvartaler_2026)
vaekst_2020_2026


# 5. Samlet tabel til rapporten 

tabel_4_3 <- vaekst_2020_2023 %>%
  rename(`2020-2023` = vaekst_pct) %>%
  left_join(rename(vaekst_2020_2025, `2020-2025` = vaekst_pct), by = "formaal") %>%
  left_join(rename(vaekst_2020_2026, `2020-2026 (samme kvartaler)` = vaekst_pct), by = "formaal")

tabel_4_3 %>% mutate(across(where(is.numeric), ~ round(.x, 1)))
