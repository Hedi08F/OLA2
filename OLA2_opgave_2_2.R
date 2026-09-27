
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
# 2. Udvælg juli, august og september 2026
# ============================================================

forv_2026K3 <- subset(
  forv_raw,
  TID >= as.Date("2026-07-01") &
    TID <= as.Date("2026-09-01")
)


# ============================================================
# 3. Find indikator-koderne F1, F2, F4, F9 og F10
# ============================================================

# Hent F-koden fra variablen INDIKATOR.
forv_2026K3$kode <- sub(
  " .*",
  "",
  forv_2026K3$INDIKATOR
)

# Behold kun de indikatorer, der skal bruges.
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


# ============================================================
# 5. Beregn kvartalsgennemsnittet for hver indikator
# ============================================================

fti_2026K3 <- aggregate(
  value ~ navn,
  data = forv_2026K3,
  FUN = mean
)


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

di_fti_2026K3
dst_fti_2026K3


# ============================================================
# 7. Forudsig væksten i 2026K3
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


# ============================================================
# 8. Vis de endelige predictions
# ============================================================

prediction_di_2026K3
prediction_dst_2026K3



# ============================================================
# Opgave 3.1 – Modellens forudsigelser
# ============================================================

# Beregn de estimerede værdier (Ŷ) for hvert kvartal
# med henholdsvis DI- og DST-modellen.

data_hush <- data_hush %>%
  mutate(
    vækst_hat_DI = predict(model_di_22),
    vækst_hat_DST = predict(model_dst_22)
  )

# Gem de relevante resultater i en separat tabel.
resultat_3_1 <- data_hush %>%
  select(
    kvartal,
    vækst,
    vækst_hat_DI,
    vækst_hat_DST
  )

# Vis de seneste 10 kvartaler.
resultat_3_1 %>%
  tail(10) %>%
  knitr::kable(
    digits = 2,
    col.names = c(
      "Kvartal",
      "Faktisk vækst",
      "Estimeret vækst (DI)",
      "Estimeret vækst (DST)"
    ),
    caption = paste(
      "Estimerede værdier for den årlige realvækst",
      "i husholdningernes forbrug – seneste 10 kvartaler"
    )
  )

# ============================================================
# Opgave 3.2 – Residualer
# ============================================================

# Beregn residualerne for begge modeller.
# Residual = faktisk værdi - estimeret værdi.

data_hush <- data_hush %>%
  mutate(
    residual_DI = vækst - vækst_hat_DI,
    residual_DST = vækst - vækst_hat_DST
  )

# Residualplot for DI-modellen.
ggplot(data_hush, aes(x = vækst_hat_DI, y = residual_DI)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualplot for DI-modellen",
    x = "Estimeret årlig realvækst (Ŷ)",
    y = "Residual"
  ) +
  theme_minimal()

# Residualplot for DST-modellen.
ggplot(data_hush, aes(x = vækst_hat_DST, y = residual_DST)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualplot for DST-modellen",
    x = "Estimeret årlig realvækst (Ŷ)",
    y = "Residual"
  ) +
  theme_minimal()

# ============================================================
# Opgave 3.3 – RSS og TSS
# ============================================================

# RSS = summen af de kvadrerede residualer.
# Residualerne er allerede beregnet i opgave 3.2.

RSS_DI <- sum(data_hush$residual_DI^2)
RSS_DST <- sum(data_hush$residual_DST^2)

# TSS = summen af de kvadrerede afvigelser
# mellem den faktiske vækst og gennemsnittet af væksten.

mean_vaekst <- mean(data_hush$vækst)

TSS <- sum(
  (data_hush$vækst - mean_vaekst)^2
)

# Vis de beregnede værdier.
RSS_DI
RSS_DST
TSS


# ------------------------------------------------------------
# Eksempel på beregningen
# ------------------------------------------------------------

# Beregn de kvadrerede residualer for hvert kvartal.
beregning_3_3 <- data_hush %>%
  mutate(
    DI_residual_i_anden = residual_DI^2,
    DST_residual_i_anden = residual_DST^2
  )

# Lav en lille tabel med de seneste 5 kvartaler
# som eksempel på, hvordan RSS beregnes.
tabel_3_3 <- beregning_3_3 %>%
  select(
    kvartal,
    vækst,
    residual_DI,
    DI_residual_i_anden,
    residual_DST,
    DST_residual_i_anden
  ) %>%
  tail(5) %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

# Vis tabellen.
knitr::kable(
  tabel_3_3,
  col.names = c(
    "Kvartal",
    "Faktisk vækst",
    "DI residual",
    "DI residual²",
    "DST residual",
    "DST residual²"
  ),
  caption = "Eksempel på beregning af residualer og kvadrerede residualer"
)

# ============================================================
# Opgave 3.4 – Forklaringsgraden
# ============================================================

# Forklaringsgraden beregnes som:
# R² = 1 - RSS / TSS

# Beregn R² for DI-modellen.
R2_DI <- 1 - RSS_DI / TSS

# Beregn R² for DST-modellen.
R2_DST <- 1 - RSS_DST / TSS

# Vis resultaterne som decimaler.
R2_DI
R2_DST

# Vis resultaterne i procent.
R2_DI * 100
R2_DST * 100