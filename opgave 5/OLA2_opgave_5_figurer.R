# OLA2 – Opgave 5: Figurer
# Kører hovedscriptet, hvis data ikke allerede findes i sessionen.

if (!exists("fald_5_4")) source("OLA2_opgave_5.R", encoding = "UTF-8")
library(ggplot2)

komma   <- function(x, d = 2) format(round(x, d), decimal.mark = ",", nsmall = d)
kilde   <- "Kilde: Eurostat (namq_10_gdp) og egne beregninger"
# Kvartaler skrives som i resten af rapporten: "2020-Q1" bliver til "2020K1"
k <- function(kvartal) sub("-Q", "K", kvartal)
tema    <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.major.y = element_blank())

# 5.1 Udviklingen – Danmark fremhævet, øvrige lande i grå
figur_5_1 <- ggplot(vaekst, aes(x = TIME_PERIOD, y = vaekst, group = land)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_line(data = filter(vaekst, land != "Danmark"), color = "grey75", linewidth = 0.5) +
  geom_line(data = filter(vaekst, land == "Danmark"), color = "#B22222", linewidth = 1) +
  scale_x_discrete(breaks = paste0(seq(2000, 2026, 4), "-Q1"), labels = seq(2000, 2026, 4)) +
  labs(title = "De største udsving i forbrugsvæksten siden 2000 ses under coronakrisen",
       subtitle = paste0("Årlig realvækst i husholdningernes forbrug, ", k(start_kvartal), "–",
                         k(slut_kvartal), ". Rød: Danmark. Grå: de øvrige otte lande"),
       x = NULL, y = "Årlig realvækst (%)", caption = kilde) +
  theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold"))

# 5.2 Gennemsnitlig vækst pr. land
figur_5_2 <- ggplot(gns_5_2, aes(x = reorder(land, gns), y = gns)) +
  geom_col(fill = "#2C6FAC", width = 0.7) +
  geom_text(aes(label = paste0(komma(gns), " %")), hjust = -0.15, size = 3.6) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = paste(gns_5_2$land[1], "har haft den højeste gennemsnitlige realvækst"),
       subtitle = paste0("Gennemsnit af den årlige realvækst pr. kvartal, ",
                         k(start_kvartal), "–", k(slut_kvartal)),
       x = NULL, y = "Gennemsnitlig årlig realvækst (%)", caption = kilde) +
  tema

# 5.3 Forskellen med og uden corona vises direkte
figur_5_3 <- ggplot(gns_5_3, aes(x = reorder(land, forskel), y = forskel)) +
  geom_col(fill = "#2C6FAC", width = 0.7) +
  geom_text(aes(label = komma(forskel), hjust = ifelse(forskel < 0, 1.15, -0.15)), size = 3.6) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = paste0(gns_5_3$land[1], "s gennemsnit ændrer sig mest, når coronaperioden fjernes"),
       subtitle = paste0("Ændring i gennemsnitlig vækst, når ", k(corona_5_3[1]), "–",
                         k(corona_5_3[2]), " fjernes (procentpoint)"),
       x = NULL, y = "Gennemsnit uden corona minus gennemsnit med corona (pp.)",
       caption = kilde) +
  tema

# 5.4 Faldet i corona-perioden med gennemsnittet for de ni lande som reference
figur_5_4 <- ggplot(fald_5_4, aes(x = reorder(land, -fald), y = fald)) +
  geom_col(fill = "#B22222", width = 0.7) +
  geom_hline(yintercept = gns_fald_alle, linetype = "dashed", color = "grey30") +
  geom_text(aes(label = komma(fald), hjust = ifelse(fald < 0, 1.15, -0.15)), size = 3.6) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = paste0(fald_5_4$land[1], ", ", fald_5_4$land[2], " og ", fald_5_4$land[3],
                      " havde de største fald i forbrugsvæksten"),
       subtitle = paste0("Gennemsnit ", k(corona_5_4[1]), "–", k(corona_5_4[2]), " minus gennemsnit ",
                         k(foer_corona[1]), "–", k(foer_corona[2]), " (procentpoint)\n",
                         "Stiplet linje: gennemsnit for de ni lande"),
       x = NULL, y = "Ændring i gennemsnitlig årlig realvækst (pp.)", caption = kilde) +
  tema

figur_5_1; figur_5_2; figur_5_3; figur_5_4
for (navn in c("figur_5_1", "figur_5_2", "figur_5_3", "figur_5_4")) {
  ggsave(paste0(navn, ".png"), get(navn), width = 9, height = 5.5, dpi = 200, bg = "white")
}