# Opgave 3.2 – Residualer

# Beregn residualerne for begge modeller.
# Residual = faktisk værdi - estimeret værdi.

data_hush <- data_hush %>%
  mutate(
    residual_DI = vækst - vækst_hat_DI,
    residual_DST = vækst - vækst_hat_DST
  )

# Figurerne (figur 7, 8 og 9) laves i OLA2_opgave_3_figur.R.
