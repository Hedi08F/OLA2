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
# Kontrol: sammenlign den manuelle beregning med modellens R².
c(
  DI_manuelt = R2_DI,
  DI_fra_model = summary(model_di_22)$r.squared,
  DST_manuelt = R2_DST,
  DST_fra_model = summary(model_dst_22)$r.squared
)