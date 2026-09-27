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
# Kontrol: manuel RSS sammenlignet med modellens residualer
c(
  DI_manuelt = RSS_DI,
  DI_fra_model = sum(residuals(model_di_22)^2),
  DST_manuelt = RSS_DST,
  DST_fra_model = sum(residuals(model_dst_22)^2)
)