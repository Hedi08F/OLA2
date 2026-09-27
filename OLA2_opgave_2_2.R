# ============================================================
# Opgave 2.2 – Forudsigelse af forbruget i 2026K3
# ============================================================

# Formål:
# At forudsige den årlige realvækst i husholdningernes
# forbrugsudgifter i 2026K3 ved hjælp af DI-FTI og DST-FTI.
#
# Modellerne estimeres på historiske data til og med 2026K2.
# 2026K3 bruges kun til prediction og indgår ikke i estimationen.


# ============================================================
# 1. Estimér modellerne på data til og med 2026K2
# ============================================================

# Y = årlig realvækst i husholdningernes forbrugsudgifter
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


# ============================================================
# 2. Hent DI-FTI og DST-FTI for 2026K3
# ============================================================

# 2026K3 findes allerede i den samlede tabel "tillid".
# Derfor bruger vi værdierne direkte herfra.

fti_k3 <- subset(
  tillid,
  kvartal == "2026K3"
)

di_fti_2026K3 <- fti_k3$di_fti
dst_fti_2026K3 <- fti_k3$dst_fti

# Kontroller værdierne.
di_fti_2026K3
dst_fti_2026K3


# ============================================================
# 3. Forudsig væksten i 2026K3
# ============================================================

prediction_di_2026K3 <- predict(
  model_di_22,
  newdata = data.frame(
    di_fti = di_fti_2026K3
  )
)

prediction_dst_2026K3 <- predict(
  model_dst_22,
  newdata = data.frame(
    dst_fti = dst_fti_2026K3
  )
)

prediction_di_2026K3
prediction_dst_2026K3


# ============================================================
# 4. Beregn 95 % prediktionsintervaller
# ============================================================

prediction_di_interval <- predict(
  model_di_22,
  newdata = data.frame(
    di_fti = di_fti_2026K3
  ),
  interval = "prediction",
  level = 0.95
)

prediction_dst_interval <- predict(
  model_dst_22,
  newdata = data.frame(
    dst_fti = dst_fti_2026K3
  ),
  interval = "prediction",
  level = 0.95
)

prediction_di_interval
prediction_dst_interval


# ============================================================
# 5. Vis de endelige resultater
# ============================================================

prediction_di_2026K3
prediction_dst_2026K3

prediction_di_interval
prediction_dst_interval
