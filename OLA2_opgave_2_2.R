
# ============================================================
# Opgave 2.2 - Forudsigelse af forbruget i 2026K3
# ============================================================

# Formål:
# At forudsige den årlige realvækst i husholdningernes
# forbrugsudgifter i 2026K3 ved hjælp af DI-FTI og DST-FTI.
#
# Modellerne estimeres på historiske data til og med 2026K2.
#
# FORV1 indeholder nu juli, august og september 2026.
# Derfor kan vi beregne et komplet FTI for 2026K3.
#
# 2026K3 bruges kun til prediction og indgår ikke
# i estimationen af modellerne.


# ============================================================
# 1. Estimér modellerne på data til og med 2026K2
# ============================================================

# Y = årlig realvækst i husholdningernes forbrugsudgifter
#
# X = henholdsvis DI-FTI og DST-FTI

model_di_22 <- lm(
  vækst ~ di_fti,
  data = data_hush
)

model_dst_22 <- lm(
  vækst ~ dst_fti,
  data = data_hush
)

summary(model_di_22)
summary(model_dst_22)

forv_check <- dst_get_data(
  table = "FORV1",
  query = forv_filter,
  lang = "da"
)

max(forv_check$TID)
# ------------------------------------------------------------
# Fortolkning af DST-modellen
# ------------------------------------------------------------

# Intercept = 1,407
# Hvis DST-FTI er 0, estimerer modellen en årlig realvækst
# på ca. 1,41 pct.
#
# Koefficienten for DST-FTI = 0,159.
# Når DST-FTI stiger med 1 point, er det forbundet med
# ca. 0,159 procentpoint højere årlig realvækst.
#
# P-værdien er meget mindre end 0,05.
# Sammenhængen er derfor statistisk signifikant.
#
# R² = 0,2714.
# Modellen forklarer ca. 27,1 % af variationen i væksten.
#
# Residual standard error = 2,356.
# Modellens fejl ligger typisk omkring 2,36 procentpoint.


# ------------------------------------------------------------
# Fortolkning af DI-modellen
# ------------------------------------------------------------

# Intercept = 2,230.
#
# Koefficienten for DI-FTI = 0,188.
# Når DI-FTI stiger med 1 point, er det forbundet med
# ca. 0,188 procentpoint højere årlig realvækst.
#
# P-værdien er meget mindre end 0,05.
# Sammenhængen er derfor statistisk signifikant.
#
# R² = 0,3843.
# Modellen forklarer ca. 38,4 % af variationen i væksten.
#
# Residual standard error = 2,166.
#
# DI-modellen har højere R² og lavere residual standard error
# end DST-modellen i det historiske datasæt.


# ============================================================
# 2. Udvælg juli, august og september 2026
# ============================================================

forv_2026K3 <- subset(
  forv_raw,
  TID >= as.Date("2026-07-01") &
    TID <= as.Date("2026-09-01")
)

# Kontroller at alle tre måneder er med.
table(forv_2026K3$TID)


# ============================================================
# 3. Find indikator-koderne F1, F2, F4, F9 og F10
# ============================================================

# Hent F-koden fra variablen INDIKATOR.
forv_2026K3$kode <- sub(
  " .*",
  "",
  forv_2026K3$INDIKATOR
)

# Behold kun de fem indikatorer, vi skal bruge.
forv_2026K3 <- subset(
  forv_2026K3,
  kode %in% c("F1", "F2", "F4", "F9", "F10")
)


# ============================================================
# 4. Giv indikatorerne korte navne
# ============================================================

navne <- c(
  F1  = "dst_fti",
  F2  = "familie_nu",
  F4  = "danmark_nu",
  F9  = "køb_nu",
  F10 = "køb_fremtid"
)

forv_2026K3$navn <- navne[forv_2026K3$kode]

# Kontroller data.
forv_2026K3[, c(
  "INDIKATOR",
  "TID",
  "value",
  "kode",
  "navn"
)]


# ============================================================
# 5. Beregn kvartalsgennemsnittet for hver indikator
# ============================================================

fti_2026K3 <- aggregate(
  value ~ navn,
  data = forv_2026K3,
  FUN = mean
)

fti_2026K3


# ============================================================
# 6. Beregn DI-FTI og DST-FTI for 2026K3
# ============================================================

# DI bruger F2, F4, F9 og F10.
di_spørgsmål <- c(
  "familie_nu",
  "danmark_nu",
  "køb_nu",
  "køb_fremtid"
)

# DI-FTI = gennemsnittet af F2, F4, F9 og F10.
di_fti_2026K3 <- mean(
  fti_2026K3$value[
    fti_2026K3$navn %in% di_spørgsmål
  ]
)

# DST-FTI = F1.
dst_fti_2026K3 <- fti_2026K3$value[
  fti_2026K3$navn == "dst_fti"
]

print(di_fti_2026K3)
print(dst_fti_2026K3)


# ============================================================
# 7. Forudsig væksten i 2026K3
# ============================================================

# Prediction med DI-modellen.
prediction_di_2026K3 <- predict(
  model_di_22,
  newdata = data.frame(
    di_fti = di_fti_2026K3
  )
)

# Prediction med DST-modellen.
prediction_dst_2026K3 <- predict(
  model_dst_22,
  newdata = data.frame(
    dst_fti = dst_fti_2026K3
  )
)


# ============================================================
# 8. Vis de endelige predictions
# ============================================================

print(prediction_di_2026K3)
print(prediction_dst_2026K3)

