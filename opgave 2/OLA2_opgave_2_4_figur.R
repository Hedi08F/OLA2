# OLA2 – Opgave 2.4: Figur
# Bruger historik_k4 og vaekst_k3_k4 fra OLA2_opgave_2_4_opdatering.R

library(ggplot2)

if (!exists("historik_k4")) source("OLA2_opgave_2_4_opdatering.R", encoding = "UTF-8")


# 1. Titel efter resultatet

if (vaekst_k3_k4 > max(historik_k4$vaekst_k3_k4)) {
  titel <- "Den nødvendige Q4-vækst er højere end i noget år siden 2015"
} else if (vaekst_k3_k4 < min(historik_k4$vaekst_k3_k4)) {
  titel <- "Den nødvendige Q4-vækst er lavere end i noget år siden 2015"
} else {
  titel <- "Den nødvendige Q4-vækst ligger inden for det historiske spænd"
}


# 2. Tekst til den røde linje (med komma som decimaltegn) 

linje_tekst <- paste0("Nødvendig vækst i 2026K4: ",
                      format(round(vaekst_k3_k4, 1), decimal.mark = ","), " %")


# 3. Figuren 

figur_q4 <- ggplot(historik_k4, aes(x = factor(aar), y = vaekst_k3_k4)) +
  geom_col(fill = "#9ECAE1", width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_hline(yintercept = vaekst_k3_k4, colour = "#C0392B", linewidth = 1) +
  geom_text(aes(label = format(round(vaekst_k3_k4, 1), decimal.mark = ",")),
            vjust = ifelse(historik_k4$vaekst_k3_k4 >= 0, -0.4, 1.3), size = 3.5) +
  annotate("text", x = 0.6, y = vaekst_k3_k4, label = linje_tekst,
           hjust = 0, vjust = -0.6, colour = "#C0392B", size = 3.8) +
  labs(title = titel,
       subtitle = "Vækst i privatforbruget fra 3. til 4. kvartal, 2015–2025 (pct.)\nRød linje: scenarie, hvis prognosen på 1,8 % for 2026 skal holde",
       x = NULL, y = "Pct.",
       caption = "Kilde: Danmarks Statistik (NKHC1), DI (maj 2026), Nationalbanken (sept. 2026) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

figur_q4

ggsave("figur_q4_noedvendig_2026.png", figur_q4, width = 9, height = 5, dpi = 200, bg = "white")