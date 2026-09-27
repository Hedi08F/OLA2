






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