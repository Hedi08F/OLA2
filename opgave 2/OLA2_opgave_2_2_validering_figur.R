# OLA2 – Opgave 2.2: Figur til valideringen af oktoberforudsigelsen
# Bruger objektet "validering" fra OLA2_opgave_2_2_validering.R

library(ggplot2)

if (!exists("validering")) source("OLA2_opgave_2_2_validering.R", encoding = "UTF-8")

komma <- function(x, d = 2) format(round(x, d), decimal.mark = ",", nsmall = d)

figur_validering <- ggplot(validering, aes(x = model, y = forudsigelse)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  # 95 % prædiktionsinterval fra oktober
  geom_errorbar(aes(ymin = nedre, ymax = oevre), width = 0.15, colour = "grey45") +
  # Forudsigelsen fra oktober
  geom_point(size = 3.5, colour = "#2E6FAD") +
  geom_text(aes(label = paste0("Forudsagt: ", komma(forudsigelse), " %")),
            hjust = -0.15, size = 3.6, colour = "#2E6FAD") +
  # Den faktiske vækst offentliggjort 20. november 2026
  geom_hline(yintercept = validering$faktisk[1], colour = "#C0392B",
             linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = 2.45, y = validering$faktisk[1],
           label = paste0("Faktisk: ", komma(validering$faktisk[1]), " %"),
           vjust = -0.6, hjust = 1, colour = "#C0392B", size = 3.6) +
  labs(title = "Begge modeller forudsagde fald, men forbruget voksede i 2026K3",
       subtitle = "Årlig realvækst i husholdningernes forbrugsudgifter. Prikker = forudsigelse fra oktober 2026,\nlodrette linjer = 95 % prædiktionsinterval, stiplet linje = faktisk vækst",
       x = NULL, y = "Årlig realvækst (%)",
       caption = "Kilde: Danmarks Statistik (NKHC1, FORV1) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

figur_validering
ggsave("figur_3_validering_2026K3.png", figur_validering, width = 8, height = 5, dpi = 200, bg = "white")
