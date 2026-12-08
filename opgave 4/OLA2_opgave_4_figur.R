# OLA2 – Opgave 4: Figurer til 4.3 og 4.4
# Figur 12: Vækst i det reale forbrug fra 2020 for de 15 forbrugsgrupper
# Figur 13: Forklaringsgrad (R²) for DI- og DST-modellerne i de 15 grupper

library(dplyr)
library(tidyr)
library(ggplot2)

# Kør analyserne først, hvis resultaterne ikke findes
if (!exists("tabel_4_3"))    source("OLA2_opgave_4_3.R", encoding = "UTF-8")
if (!exists("resultat_4_4")) source("OLA2_opgave_4_4.R", encoding = "UTF-8")

kilde <- "Kilde: Danmarks Statistik (NKHC021 og FORV1) og egne beregninger"

tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "top",
        plot.caption = element_text(hjust = 0, size = 9))


# Figur 12 – vækst fra 2020 
# Fjern koden (fx "CPM ") fra gruppenavnet
vaekst_figur <- tabel_4_3 %>%
  mutate(gruppe = sub("^CP. ", "", formaal)) %>%
  select(gruppe, `2020-2023`, `2020-2026 (samme kvartaler)`)

# Lang form: én række pr. gruppe og periode
vaekst_figur <- vaekst_figur %>%
  pivot_longer(cols = -gruppe, names_to = "periode", values_to = "vaekst")

# Største stigning 2020-2023 øverst
raekkefoelge <- rev(sub("^CP. ", "", tabel_4_3$formaal))
vaekst_figur$gruppe <- factor(vaekst_figur$gruppe, levels = raekkefoelge)

figur_12 <- ggplot(vaekst_figur, aes(x = gruppe, y = vaekst, fill = periode)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey40") +
  coord_flip() +
  scale_fill_manual(values = c("2020-2023" = "#9ECAE1",
                               "2020-2026 (samme kvartaler)" = "deepskyblue4"),
                    labels = c("2020–2023", "2020–2026 (K1–K3)")) +
  labs(title = "Restauranter og hoteller steg mest – både til 2023 og til 2026",
       subtitle = "Ændring i det reale forbrug fra 2020 (pct., 2020-priser, kædede værdier)",
       x = NULL, y = "Ændring i pct.", fill = NULL, caption = kilde) +
  tema

ggsave("figur_12_vaekst_forbrugsgrupper.png", figur_12,
       width = 9, height = 6, dpi = 200, bg = "white")


# Figur 13 – R² for DI og DST 

r2_figur <- resultat_4_4 %>%
  mutate(gruppe = sub("^CP. ", "", formaal)) %>%
  select(gruppe, DI = R2_DI, DST = R2_DST)

r2_figur <- r2_figur %>%
  pivot_longer(cols = -gruppe, names_to = "indikator", values_to = "R2")

# Højeste R² for DI øverst
raekkefoelge_r2 <- rev(sub("^CP. ", "", resultat_4_4$formaal))
r2_figur$gruppe <- factor(r2_figur$gruppe, levels = raekkefoelge_r2)

figur_13 <- ggplot(r2_figur, aes(x = gruppe, y = R2, fill = indikator)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("DI" = "deepskyblue3", "DST" = "grey60"),
                    labels = c("DI-FTI", "DST-FTI")) +
  labs(title = "DI-FTI forklarer mest i 13 af 15 forbrugsgrupper",
       subtitle = "Forklaringsgrad (R²) for årlig realvækst, 2000K1–2026K3",
       x = NULL, y = "R²", fill = NULL, caption = kilde) +
  tema

ggsave("figur_13_R2_forbrugsgrupper.png", figur_13,
       width = 9, height = 6, dpi = 200, bg = "white")

print(figur_12)
print(figur_13)