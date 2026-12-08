# OLA2 – Opgave 3: Figur 7, 8 og 9 (residualer)
# Bruger modellerne fra opgave 2.2 (model_di_22 og model_dst_22).
# Figur 7 og 8 har samme akser, så de to modeller kan sammenlignes direkte.

library(dplyr)
library(ggplot2)

# Kør opgave 2.1 og 2.2, hvis modellerne ikke allerede findes.
if (!exists("model_di_22")) {
  source("../opgave 2/OLA2_opgave_2_1.R", encoding = "UTF-8", chdir = TRUE)
  source("../opgave 2/OLA2_opgave_2_2.R", encoding = "UTF-8", chdir = TRUE)
}


# 1. Estimerede værdier og residualer 

resid_data <- data_hush %>%
  mutate(vaekst_hat_DI  = fitted(model_di_22),
         vaekst_hat_DST = fitted(model_dst_22),
         residual_DI    = residuals(model_di_22),
         residual_DST   = residuals(model_dst_22),
         aar            = as.integer(substr(kvartal, 1, 4)))

# Fælles akser for figur 7 og 8
y_graense <- range(c(resid_data$residual_DI, resid_data$residual_DST))
x_graense <- range(c(resid_data$vaekst_hat_DI, resid_data$vaekst_hat_DST))

# Fælles udseende
tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())

kilde <- "Kilde: Danmarks Statistik (FORV1 og NKHC1) og egne beregninger"


# 2. Figur 7 – DI-modellen: residualer mod estimerede værdier 

figur_7 <- ggplot(resid_data, aes(x = vaekst_hat_DI, y = residual_DI)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(colour = "deepskyblue3", size = 2) +
  coord_cartesian(xlim = x_graense, ylim = y_graense) +
  labs(title = "DI-modellen: intet tydeligt tragtformet mønster",
       x = "Estimeret årlig realvækst, Ŷ (pct.)",
       y = "Residual (procentpoint)", caption = kilde) +
  tema

figur_7
ggsave("figur_7_residualer_DI.png", figur_7, width = 8, height = 4.5, dpi = 200, bg = "white")


# 3. Figur 8 – DST-modellen: residualer mod estimerede værdier 

figur_8 <- ggplot(resid_data, aes(x = vaekst_hat_DST, y = residual_DST)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(colour = "deepskyblue3", size = 2) +
  coord_cartesian(xlim = x_graense, ylim = y_graense) +
  labs(title = "DST-modellen: residualerne spreder sig mere",
       x = "Estimeret årlig realvækst, Ŷ (pct.)",
       y = "Residual (procentpoint)", caption = kilde) +
  tema

figur_8
ggsave("figur_8_residualer_DST.png", figur_8, width = 8, height = 4.5, dpi = 200, bg = "white")


# 4. Figur 9 – DST-modellen: residualer over tid 

# Ét mærke på x-aksen for hvert andet år (første kvartal)
aar_maerker <- resid_data$kvartal[grepl("K1$", resid_data$kvartal) & resid_data$aar %% 2 == 0]

figur_9 <- ggplot(resid_data, aes(x = kvartal, y = residual_DST, group = 1)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_line(colour = "deepskyblue3") +
  geom_point(colour = "#C0392B", size = 1.5) +
  scale_x_discrete(breaks = aar_maerker, labels = substr(aar_maerker, 1, 4)) +
  labs(title = "DST-modellen undervurderer ofte forbrugsvæksten i 2025–2026",
       subtitle = "Positive residualer: den faktiske vækst var højere end modellens estimat",
       x = NULL, y = "Residual (procentpoint)", caption = kilde) +
  tema

figur_9
ggsave("figur_9_residualer_over_tid_DST.png", figur_9, width = 9, height = 4.5, dpi = 200, bg = "white")
