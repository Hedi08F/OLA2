# OLA2 – Opgave 2.2: Forudsigelse af forbruget i 2026K4
#
# Modellerne estimeres på alle kvartaler med både forbrugertillid og
# faktisk forbrugsvækst: 2000K1-2026K3 (data hentet december 2026).
# Derefter forudsiger vi den årlige realvækst i 2026K4.
#
# Y = årlig realvækst i husholdningernes forbrugsudgifter
# X = DI-FTI eller DST-FTI

library(dplyr)

if (!exists("data_hush")) source("OLA2_opgave_2_1.R", encoding = "UTF-8")


# 1. Estimér modellerne 

range(data_hush$kvartal)   # skal være 2000K1 til 2026K3
nrow(data_hush)            # skal være 107

model_di_22  <- lm(vækst ~ di_fti,  data = data_hush)
model_dst_22 <- lm(vækst ~ dst_fti, data = data_hush)

summary(model_di_22)
summary(model_dst_22)

# Kontrol: begge modeller bruger 107 kvartaler uden manglende værdier
stopifnot(nobs(model_di_22) == 107, nobs(model_dst_22) == 107,
          !anyNA(data_hush[, c("vækst", "di_fti", "dst_fti")]))


# 2. Forbrugertilliden i 2026K4 
# Da data hentes i december, findes kun oktober og november.
# Vi bruger gennemsnittet af de to måneder.

k4_maaneder <- forv_raw %>%
  filter(TID >= as.Date("2026-10-01"), TID <= as.Date("2026-12-01")) %>%
  mutate(kode = sub(" .*", "", INDIKATOR))

antal_maaneder_k4 <- length(unique(k4_maaneder$TID))
antal_maaneder_k4          # 2 = oktober og november

# Kontrol: alle fem spørgsmål (F1, F2, F4, F9, F10) findes i hver måned
k4_brugte <- filter(k4_maaneder, kode %in% c("F1", "F2", "F4", "F9", "F10"), !is.na(value))
stopifnot(nrow(k4_brugte) == 5 * antal_maaneder_k4)

k4 <- k4_brugte %>%
  group_by(kode) %>%
  summarise(vaerdi = mean(value), .groups = "drop")

dst_fti_2026K4 <- k4$vaerdi[k4$kode == "F1"]
di_fti_2026K4  <- mean(k4$vaerdi[k4$kode %in% c("F2", "F4", "F9", "F10")])

dst_fti_2026K4
di_fti_2026K4


# 3. Forudsigelse med 95 % prædiktionsinterval 

forudsigelse_di  <- predict(model_di_22,  newdata = data.frame(di_fti = di_fti_2026K4),
                            interval = "prediction", level = 0.95)
forudsigelse_dst <- predict(model_dst_22, newdata = data.frame(dst_fti = dst_fti_2026K4),
                            interval = "prediction", level = 0.95)


# 4. Samlet tabel til rapporten 

tabel_2_2 <- data.frame(
  model       = c("DI-FTI", "DST-FTI"),
  skaering    = c(coef(model_di_22)[1], coef(model_dst_22)[1]),
  haeldning   = c(coef(model_di_22)[2], coef(model_dst_22)[2]),
  R2          = c(summary(model_di_22)$r.squared, summary(model_dst_22)$r.squared),
  fti_2026K4  = c(di_fti_2026K4, dst_fti_2026K4),
  forudsagt   = c(forudsigelse_di[1, "fit"], forudsigelse_dst[1, "fit"]),
  nedre       = c(forudsigelse_di[1, "lwr"], forudsigelse_dst[1, "lwr"]),
  oevre       = c(forudsigelse_di[1, "upr"], forudsigelse_dst[1, "upr"]),
  row.names = NULL)

tabel_2_2 %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
