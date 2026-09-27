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