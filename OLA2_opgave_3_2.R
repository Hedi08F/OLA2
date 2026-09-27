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


# ------------------------------------------------------------
# Residualer mod estimerede værdier
# ------------------------------------------------------------

# DI-modellen
ggplot(data_hush, aes(x = vækst_hat_DI, y = residual_DI)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualplot for DI-modellen",
    x = "Estimeret årlig realvækst (Ŷ)",
    y = "Residual"
  ) +
  theme_minimal()

# DST-modellen
ggplot(data_hush, aes(x = vækst_hat_DST, y = residual_DST)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualplot for DST-modellen",
    x = "Estimeret årlig realvækst (Ŷ)",
    y = "Residual"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# Supplement: residualer over tid
# ------------------------------------------------------------

# Plottet mod de estimerede værdier viser ikke rækkefølgen
# i tid. Derfor supplerer vi med et kronologisk plot.

# DI-modellen
ggplot(
  data_hush,
  aes(x = kvartal, y = residual_DI, group = 1)
) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_discrete(
    breaks = data_hush$kvartal[
      seq(1, nrow(data_hush), by = 8)
    ]
  ) +
  labs(
    title = "Residualer over tid for DI-modellen",
    x = "Kvartal",
    y = "Residual (procentpoint)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# DST-modellen
ggplot(
  data_hush,
  aes(x = kvartal, y = residual_DST, group = 1)
) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_discrete(
    breaks = data_hush$kvartal[
      seq(1, nrow(data_hush), by = 8)
    ]
  ) +
  labs(
    title = "Residualer over tid for DST-modellen",
    x = "Kvartal",
    y = "Residual (procentpoint)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
ggplot(
  data_hush,
  aes(x = kvartal, y = residual_DI, group = 1)
) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_discrete(
    breaks = data_hush$kvartal[
      seq(1, nrow(data_hush), by = 8)
    ]
  ) +
  labs(
    title = "Residualer over tid for DI-modellen",
    x = "Kvartal",
    y = "Residual (procentpoint)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )