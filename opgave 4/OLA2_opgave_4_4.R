# OLA2 – Opgave 4.4: 30 simple lineære regressioner
#
# For hver af de 15 forbrugsgrupper i NKHC021 estimerer vi to modeller:
#   årlig realvækst ~ DST-FTI   og   årlig realvækst ~ DI-FTI
# Alle summary() gemmes i to lister, som opgaven beder om.

library(dkstat)
library(dplyr)
library(tidyr)


# 1. Forbrug: årlig realvækst pr. forbrugsgruppe 

forbrug <- dst_get_data(table = "NKHC021", lang = "da",
  query = list(FORMAAAL = "*", PRISENHED = "2020-priser, kædede værdier",
               SÆSON = "Sæsonkorrigeret", Tid = "*"))
names(forbrug) <- c("formaal", "prisenhed", "saeson", "tid", "vaerdi")

# Obs: tid er dato-tid i dansk tid. as.Date() ville flytte 1. januar til 31. december.
forbrug <- forbrug %>%
  filter(formaal != "CPT I alt", !is.na(vaerdi)) %>%
  mutate(aar = as.integer(format(tid, "%Y")),
         kvartal = (as.integer(format(tid, "%m")) - 1) %/% 3 + 1) %>%
  arrange(formaal, aar, kvartal) %>%
  group_by(formaal) %>%
  # Årlig realvækst: samme kvartal året før (lag 4). Data fra 1999 bruges kun hertil.
  mutate(realvaekst = (vaerdi / lag(vaerdi, 4) - 1) * 100) %>%
  ungroup() %>%
  filter(aar >= 2000, !is.na(realvaekst))


# 2. Forbrugertillid: kvartalsgennemsnit af månederne 
dst_spm <- "F1"
di_spm  <- c("F2", "F4", "F9", "F10")

tillid <- dst_get_data(table = "FORV1", lang = "da",
  query = list(INDIKATOR = "*", Tid = "*"))
names(tillid) <- c("indikator", "tid", "vaerdi")

tillid_kvartal <- tillid %>%
  mutate(kode = sub(" .*", "", indikator),
         aar = as.integer(format(tid, "%Y")),
         kvartal = (as.integer(format(tid, "%m")) - 1) %/% 3 + 1) %>%
  filter(kode %in% c(dst_spm, di_spm), aar >= 2000, !is.na(vaerdi)) %>%
  group_by(kode, aar, kvartal) %>%
  summarise(maaneder = n(), vaerdi = mean(vaerdi), .groups = "drop") %>%
  filter(maaneder == 3)                        # kun hele kvartaler

fti <- tillid_kvartal %>%
  select(kode, aar, kvartal, vaerdi) %>%
  pivot_wider(names_from = kode, values_from = vaerdi) %>%
  mutate(DST_FTI = F1,
         DI_FTI = (F2 + F4 + F9 + F10) / 4) %>%   # DI-FTI som i opgave 2
  select(aar, kvartal, DST_FTI, DI_FTI)


# 3. Saml forbrug og forbrugertillid 

reg_data <- forbrug %>%
  select(formaal, aar, kvartal, realvaekst) %>%
  inner_join(fti, by = c("aar", "kvartal"))

# Kontrol: samme periode og samme antal kvartaler for alle 15 grupper
kontrol_4_4 <- reg_data %>%
  group_by(formaal) %>%
  summarise(fra = paste0(min(aar), "K", kvartal[which.min(aar * 4 + kvartal)]),
            til = paste0(max(aar), "K", kvartal[which.max(aar * 4 + kvartal)]),
            kvartaler = n(), .groups = "drop")
kontrol_4_4
stopifnot(nrow(kontrol_4_4) == 15, length(unique(kontrol_4_4$kvartaler)) == 1)


# 4. 30 regressioner med loop – summary gemmes i lister 

grupper <- sort(unique(reg_data$formaal))
DST_summary <- list()
DI_summary  <- list()

for (g in grupper) {
  data_g <- filter(reg_data, formaal == g)
  DST_summary[[g]] <- summary(lm(realvaekst ~ DST_FTI, data = data_g))
  DI_summary[[g]]  <- summary(lm(realvaekst ~ DI_FTI,  data = data_g))
}

length(DST_summary)   # skal være 15
length(DI_summary)    # skal være 15


# 5. Resultattabel: R², hældning og p-værdi 

hent_tal <- function(s) {
  c(R2 = s$r.squared,
    haeldning = s$coefficients[2, "Estimate"],
    p = s$coefficients[2, "Pr(>|t|)"])
}

resultat_4_4 <- data.frame(
  formaal = grupper,
  t(sapply(DST_summary, hent_tal)),
  t(sapply(DI_summary, hent_tal)),
  row.names = NULL)
names(resultat_4_4) <- c("formaal", "R2_DST", "haeldning_DST", "p_DST",
                         "R2_DI", "haeldning_DI", "p_DI")

resultat_4_4 <- resultat_4_4 %>%
  mutate(signifikant_DST = p_DST < 0.05,
         signifikant_DI  = p_DI < 0.05,
         hoejest_R2 = ifelse(R2_DI > R2_DST, "DI", "DST")) %>%
  arrange(desc(R2_DI))

resultat_4_4 %>% mutate(across(where(is.numeric), ~ round(.x, 3)))

# Opsummering
opsummering_4_4 <- c(
  DI_hoejest_R2   = sum(resultat_4_4$hoejest_R2 == "DI"),
  DI_signifikant  = sum(resultat_4_4$signifikant_DI),
  DST_signifikant = sum(resultat_4_4$signifikant_DST),
  positive_signifikante = sum((resultat_4_4$signifikant_DI & resultat_4_4$haeldning_DI > 0) |
                              (resultat_4_4$signifikant_DST & resultat_4_4$haeldning_DST > 0)))
opsummering_4_4
