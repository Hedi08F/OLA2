# OLA2 – Opgave 1: Figur over boligernes fordeling på bykategori
# Kører hovedscriptet, hvis data ikke allerede findes i sessionen.

if (!exists("fordeling")) source("OLA2_opgave_1.R", encoding = "UTF-8")
library(ggplot2)

komma <- function(x, d = 1) format(round(x, d), decimal.mark = ",", nsmall = d)

# Intervaller som tekst, fx "under 10.000" og "20.000–49.999" (følger graenser automatisk)
tal  <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
fra  <- head(graenser, -1)
til  <- tail(graenser, -1) - 1
interval <- ifelse(fra == 0, paste("under", tal(til + 1)),
                   ifelse(is.infinite(til), paste0(tal(fra), " eller flere"),
                          paste0(tal(fra), "–", tal(til))))
names(interval) <- kategorier

stoerst <- fordeling[which.max(fordeling$andel), ]
titel   <- paste0(komma(stoerst$andel, 0), " % af boligerne ligger i postbyer med ",
                  interval[as.character(stoerst$bycat)], " indbyggere")

figur_1 <- ggplot(fordeling, aes(x = bycat, y = andel)) +
  geom_col(fill = "#2C6FAC", width = 0.7) +
  geom_text(aes(label = paste0(komma(andel), " %")), vjust = -0.5, size = 3.8) +
  scale_x_discrete(labels = paste0(kategorier, "\n(", interval, ")")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = titel,
    subtitle = paste0("Andel af boliger med bykategori, N = ",
                      format(sum(fordeling$n), big.mark = ".", decimal.mark = ",")),
    x = NULL, y = "Andel af boliger (%)",
    caption = "Kilde: Danmarks Statistik (POSTNR1), boligsiden.csv og egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.major.x = element_blank())

figur_1
ggsave("figur_1_bykategori.png", figur_1, width = 8, height = 5, dpi = 200, bg = "white")


# FIGUR 2: BOLIGER SAMMENLIGNET MED BEFOLKNINGEN 
library(tidyr)

fig2_data <- sammenligning_1 %>%
  select(bycat, `Boliger i OLA 1` = andel_boliger, Befolkning = andel_befolkning) %>%
  pivot_longer(-bycat, names_to = "gruppe", values_to = "andel") %>%
  mutate(gruppe = factor(gruppe, levels = c("Boliger i OLA 1", "Befolkning")))

# Titlen bygger på kategorien med den største forskel
stoerst_forskel <- sammenligning_1[which.max(abs(sammenligning_1$andel_boliger -
                                                   sammenligning_1$andel_befolkning)), ]
titel_2 <- paste0("I kategorien ", stoerst_forskel$bycat, " ligger ",
                  komma(stoerst_forskel$andel_boliger), " % af boligerne, men ",
                  komma(stoerst_forskel$andel_befolkning), " % af befolkningen")

figur_2 <- ggplot(fig2_data, aes(x = bycat, y = andel, fill = gruppe)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = komma(andel)), position = position_dodge(width = 0.75),
            vjust = -0.5, size = 3.4) +
  scale_fill_manual(values = c(`Boliger i OLA 1` = "#2C6FAC", Befolkning = "#B0B7BF")) +
  scale_x_discrete(labels = paste0(kategorier, "\n(", interval, ")")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = titel_2,
       subtitle = paste0("Andel af boliger med bykategori (N = ",
                         format(sum(fordeling$n), big.mark = ".", decimal.mark = ","),
                         ") og andel af befolkningen, pct."),
       x = NULL, y = "Andel (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (POSTNR1, 1. januar 2026), boligsiden.csv og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "top",
        legend.justification = "left", panel.grid.major.x = element_blank())

figur_2
ggsave("figur_2_boliger_befolkning.png", figur_2, width = 9, height = 5, dpi = 200, bg = "white")