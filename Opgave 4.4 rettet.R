#Opgave 4.4 rettet

# ============================================================
# OPGAVE 4.4 – 30 SIMPLE LINEÆRE REGRESSIONER
# ÅRLIG REALVÆKST I FORBRUG ~ FORBRUGERTILLID
# ============================================================

library(dkstat)
library(tidyverse)
library(ggplot2)


# ============================================================
# 1. HENT FORBRUGSDATA – NKHC021
# ============================================================

meta_forbrug <- dst_meta(
  table = "NKHC021",
  lang = "da"
)

meta_forbrug$variables
meta_forbrug$values


forbrug <- dst_get_data(
  table = "NKHC021",
  
  query = list(
    FORMAAAL = "*",
    PRISENHED = "2020-priser, kædede værdier",
    SÆSON = "Sæsonkorrigeret",
    Tid = "*"
  ),
  
  lang = "da"
)


# ============================================================
# 2. OMDØB KOLONNER
# ============================================================

names(forbrug) <- c(
  "Formål",
  "Prisenhed",
  "Sæson",
  "Tid",
  "Værdi"
)

head(forbrug)


# ============================================================
# 3. RENS DATA
# ============================================================

forbrug <- forbrug %>%
  filter(Formål != "CPT I alt") %>%
  filter(!is.na(Værdi)) %>%
  distinct()


# Kontroller data

unique(forbrug$Formål)

length(unique(forbrug$Formål))

sum(is.na(forbrug$Værdi))

sum(duplicated(forbrug))


# ============================================================
# 4. LAV ÅR OG KVARTAL
# ============================================================

forbrug <- forbrug %>%
  mutate(
    aar = as.numeric(substr(Tid, 1, 4)),
    maaned = as.numeric(substr(Tid, 6, 7)),
    
    kvartal = ifelse(
      maaned == 1, 1,
      ifelse(
        maaned == 4, 2,
        ifelse(
          maaned == 7, 3, 4
        )
      )
    )
  )


# ============================================================
# 5. BEHOLD DATA FRA 1999
# ============================================================

# Vi skal bruge 1999 til at beregne årlig realvækst
# for 2000.
#
# Eksempel:
# Q1 2000 sammenlignes med Q1 1999.

forbrug <- forbrug %>%
  filter(aar >= 1999)


# Kontroller

tail(forbrug)

table(forbrug$aar, forbrug$kvartal)


# ============================================================
# 6. BEREGN ÅRLIG REALVÆKST
# ============================================================

# Fordi vi har kvartalsdata, bruger vi lag(4).
#
# Det betyder:
# Q1 sammenlignes med Q1 året før
# Q2 sammenlignes med Q2 året før
# osv.
#
# Formel:
# ((forbrug / forbrug året før) - 1) * 100

forbrug_vaekst <- forbrug %>%
  arrange(Formål, aar, kvartal) %>%
  group_by(Formål) %>%
  mutate(
    realvaekst =
      (Værdi / lag(Værdi, 4) - 1) * 100
  ) %>%
  filter(aar >= 2000) %>%
  filter(!is.na(realvaekst))


# Kontroller

head(forbrug_vaekst)

tail(forbrug_vaekst)


# Nu er realvaekst vores Y-variabel.
# 1999 indgår ikke i regressionerne.
# Det blev kun brugt til at beregne væksten for 2000.


# ============================================================
# 7. HENT FORBRUGERTILLID – FORV1
# ============================================================

meta_tillid <- dst_meta(
  table = "FORV1",
  lang = "da"
)

meta_tillid$variables
meta_tillid$values


tillid <- dst_get_data(
  table = "FORV1",
  
  query = list(
    INDIKATOR = "*",
    Tid = "*"
  ),
  
  lang = "da"
)


# ============================================================
# 8. OMDØB KOLONNER
# ============================================================

names(tillid) <- c(
  "Indikator",
  "Tid",
  "Værdi"
)

head(tillid)

unique(tillid$Indikator)


# ============================================================
# 9. LAV MÅNED OM TIL KVARTAL
# ============================================================

tillid <- tillid %>%
  mutate(
    aar = as.numeric(substr(Tid, 1, 4)),
    maaned = as.numeric(substr(Tid, 6, 7)),
    
    kvartal = ifelse(
      maaned <= 3, 1,
      ifelse(
        maaned <= 6, 2,
        ifelse(
          maaned <= 9, 3, 4
        )
      )
    )
  ) %>%
  filter(aar >= 2000)


# ============================================================
# 10. LAV DST'S FORBRUGERTILLIDSINDIKATOR
# ============================================================

DST <- tillid %>%
  filter(
    Indikator == "F1 Forbrugertillidsindikatoren"
  ) %>%
  group_by(
    aar,
    kvartal
  ) %>%
  summarise(
    DST_FTI = mean(Værdi, na.rm = TRUE),
    .groups = "drop"
  )


# Kontroller

DST

nrow(DST)

tail(DST)


# ============================================================
# 11. FIND DE 4 INDIKATORER TIL DI
# ============================================================

DI_data <- tillid %>%
  filter(
    
    Indikator ==
      "F2 Familiens økonomiske situation i dag, sammenlignet med for et år siden" |
      
      Indikator ==
      "F4 Danmarks økonomiske situation i dag, sammenlignet med for et år siden" |
      
      Indikator ==
      "F9 Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket" |
      
      Indikator ==
      "F10 Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
    
  )


# Kontroller at vi har 4 spørgsmål

unique(DI_data$Indikator)

length(unique(DI_data$Indikator))


# ============================================================
# 12. LAV DI-SPØRGSMÅLENE OM TIL KVARTALER
# ============================================================

DI_kvartal <- DI_data %>%
  group_by(
    aar,
    kvartal,
    Indikator
  ) %>%
  summarise(
    gennemsnit = mean(Værdi, na.rm = TRUE),
    .groups = "drop"
  )

DI_kvartal


# ============================================================
# 13. BEREGN DI'S SAMLEDE FORBRUGERTILLIDSINDIKATOR
# ============================================================

DI <- DI_kvartal %>%
  group_by(
    aar,
    kvartal
  ) %>%
  summarise(
    DI_FTI = mean(gennemsnit, na.rm = TRUE),
    .groups = "drop"
  )


# Kontroller

DI

nrow(DI)

tail(DI)


# ============================================================
# NU HAR VI VORES TO X-VARIABLER:
#
# DST_FTI
# DI_FTI
#
# OG VORES Y-VARIABLER:
#
# ÅRLIG REALVÆKST I DE 15 FORBRUGSGRUPPER
# ============================================================


# ============================================================
# 14. LAV DE 15 REALVÆKSTRATER BREDE
# ============================================================

forbrug_bred <- forbrug_vaekst %>%
  select(
    aar,
    kvartal,
    Formål,
    realvaekst
  ) %>%
  pivot_wider(
    names_from = Formål,
    values_from = realvaekst
  )


# Kontroller

head(forbrug_bred)

tail(forbrug_bred)

nrow(forbrug_bred)


# ============================================================
# 15. SAML REALVÆKST, DST OG DI
# ============================================================

reg_data <- forbrug_bred %>%
  inner_join(
    DST,
    by = c("aar", "kvartal")
  ) %>%
  inner_join(
    DI,
    by = c("aar", "kvartal")
  )


# inner_join sikrer, at vi kun bruger kvartaler,
# hvor vi både har:
#
# - årlig realvækst
# - DST
# - DI


# ============================================================
# 16. KONTROLLER REGRESSIONSDATA
# ============================================================

head(reg_data)

tail(reg_data)

nrow(reg_data)

sum(is.na(reg_data$DST_FTI))

sum(is.na(reg_data$DI_FTI))

sum(is.na(reg_data))


# Se perioden

reg_data %>%
  select(aar, kvartal) %>%
  head()

reg_data %>%
  select(aar, kvartal) %>%
  tail()


# ============================================================
# 17. 15 SIMPLE LINEÆRE REGRESSIONER MED DST
# ============================================================

# Y = årlig realvækst i forbrugsgruppen (%)
# X = DST's forbrugertillid (nettotal)


DST_1 <- lm(`CPA Fødevarer mv.` ~ DST_FTI, data = reg_data)

DST_2 <- lm(`CPB Drikkevarer og tobak mv.` ~ DST_FTI, data = reg_data)

DST_3 <- lm(`CPC Beklædning og fodtøj` ~ DST_FTI, data = reg_data)

DST_4 <- lm(`CPD Boligbenyttelse` ~ DST_FTI, data = reg_data)

DST_5 <- lm(`CPE Elektricitet, fjernvarme og andet brændsel` ~ DST_FTI, data = reg_data)

DST_6 <- lm(`CPF Boligudstyr, husholdningstjenester mv.` ~ DST_FTI, data = reg_data)

DST_7 <- lm(`CPG Medicin, lægeudgifter o.l.` ~ DST_FTI, data = reg_data)

DST_8 <- lm(`CPH Køb af køretøjer` ~ DST_FTI, data = reg_data)

DST_9 <- lm(`CPI Drift af køretøjer og transporttjenester` ~ DST_FTI, data = reg_data)

DST_10 <- lm(`CPJ Information og kommunikation` ~ DST_FTI, data = reg_data)

DST_11 <- lm(`CPK Fritid, sport og kultur` ~ DST_FTI, data = reg_data)

DST_12 <- lm(`CPL Undervisning` ~ DST_FTI, data = reg_data)

DST_13 <- lm(`CPM Restauranter og hoteller` ~ DST_FTI, data = reg_data)

DST_14 <- lm(`CPN Forsikring og finansielle tjenester` ~ DST_FTI, data = reg_data)

DST_15 <- lm(`CPO Andre varer og tjenester` ~ DST_FTI, data = reg_data)


# ============================================================
# 18. GEM DST-RESULTATER
# ============================================================

DST_summary <- list(
  summary(DST_1),
  summary(DST_2),
  summary(DST_3),
  summary(DST_4),
  summary(DST_5),
  summary(DST_6),
  summary(DST_7),
  summary(DST_8),
  summary(DST_9),
  summary(DST_10),
  summary(DST_11),
  summary(DST_12),
  summary(DST_13),
  summary(DST_14),
  summary(DST_15)
)


DST_summary[[1]]
DST_summary[[2]]
DST_summary[[3]]
DST_summary[[4]]
DST_summary[[5]]
DST_summary[[6]]
DST_summary[[7]]
DST_summary[[8]]
DST_summary[[9]]
DST_summary[[10]]
DST_summary[[11]]
DST_summary[[12]]
DST_summary[[13]]
DST_summary[[14]]
DST_summary[[15]]


# ============================================================
# 19. 15 SIMPLE LINEÆRE REGRESSIONER MED DI
# ============================================================

# Y = årlig realvækst i forbrugsgruppen (%)
# X = DI's forbrugertillid (nettotal)


DI_1 <- lm(`CPA Fødevarer mv.` ~ DI_FTI, data = reg_data)

DI_2 <- lm(`CPB Drikkevarer og tobak mv.` ~ DI_FTI, data = reg_data)

DI_3 <- lm(`CPC Beklædning og fodtøj` ~ DI_FTI, data = reg_data)

DI_4 <- lm(`CPD Boligbenyttelse` ~ DI_FTI, data = reg_data)

DI_5 <- lm(`CPE Elektricitet, fjernvarme og andet brændsel` ~ DI_FTI, data = reg_data)

DI_6 <- lm(`CPF Boligudstyr, husholdningstjenester mv.` ~ DI_FTI, data = reg_data)

DI_7 <- lm(`CPG Medicin, lægeudgifter o.l.` ~ DI_FTI, data = reg_data)

DI_8 <- lm(`CPH Køb af køretøjer` ~ DI_FTI, data = reg_data)

DI_9 <- lm(`CPI Drift af køretøjer og transporttjenester` ~ DI_FTI, data = reg_data)

DI_10 <- lm(`CPJ Information og kommunikation` ~ DI_FTI, data = reg_data)

DI_11 <- lm(`CPK Fritid, sport og kultur` ~ DI_FTI, data = reg_data)

DI_12 <- lm(`CPL Undervisning` ~ DI_FTI, data = reg_data)

DI_13 <- lm(`CPM Restauranter og hoteller` ~ DI_FTI, data = reg_data)

DI_14 <- lm(`CPN Forsikring og finansielle tjenester` ~ DI_FTI, data = reg_data)

DI_15 <- lm(`CPO Andre varer og tjenester` ~ DI_FTI, data = reg_data)


# ============================================================
# 20. GEM DI-RESULTATER
# ============================================================

DI_summary <- list(
  summary(DI_1),
  summary(DI_2),
  summary(DI_3),
  summary(DI_4),
  summary(DI_5),
  summary(DI_6),
  summary(DI_7),
  summary(DI_8),
  summary(DI_9),
  summary(DI_10),
  summary(DI_11),
  summary(DI_12),
  summary(DI_13),
  summary(DI_14),
  summary(DI_15)
)


DI_summary[[1]]
DI_summary[[2]]
DI_summary[[3]]
DI_summary[[4]]
DI_summary[[5]]
DI_summary[[6]]
DI_summary[[7]]
DI_summary[[8]]
DI_summary[[9]]
DI_summary[[10]]
DI_summary[[11]]
DI_summary[[12]]
DI_summary[[13]]
DI_summary[[14]]
DI_summary[[15]]


# ============================================================
# 21. KONTROLLER AT VI HAR 30 REGRESSIONER
# ============================================================

length(DST_summary)
length(DI_summary)

# ============================================================
# SAMMENLIGN DST OG DI
# ============================================================

Formål <- c(
  "Fødevarer mv.",
  "Drikkevarer og tobak mv.",
  "Beklædning og fodtøj",
  "Boligbenyttelse",
  "Elektricitet, fjernvarme og andet brændsel",
  "Boligudstyr, husholdningstjenester mv.",
  "Medicin, lægeudgifter o.l.",
  "Køb af køretøjer",
  "Drift af køretøjer og transporttjenester",
  "Information og kommunikation",
  "Fritid, sport og kultur",
  "Undervisning",
  "Restauranter og hoteller",
  "Forsikring og finansielle tjenester",
  "Andre varer og tjenester"
)


# TOMME VEKTORER

R2_DST <- c()
R2_DI <- c()

p_DST <- c()
p_DI <- c()

koef_DST <- c()
koef_DI <- c()


# HENT RESULTATER FRA ALLE 30 REGRESSIONER

for(i in 1:15) {
  
  # R²
  R2_DST[i] <- DST_summary[[i]]$r.squared
  R2_DI[i] <- DI_summary[[i]]$r.squared
  
  # p-værdi
  p_DST[i] <- DST_summary[[i]]$coefficients[2, 4]
  p_DI[i] <- DI_summary[[i]]$coefficients[2, 4]
  
  # Koefficient
  koef_DST[i] <- DST_summary[[i]]$coefficients[2, 1]
  koef_DI[i] <- DI_summary[[i]]$coefficients[2, 1]
}


# SAML RESULTATER

sammenligning <- data.frame(
  Formål = Formål,
  R2_DST = R2_DST,
  R2_DI = R2_DI,
  Koefficient_DST = koef_DST,
  Koefficient_DI = koef_DI,
  p_DST = p_DST,
  p_DI = p_DI
)


# LAV R² OM TIL PROCENT

sammenligning <- sammenligning %>%
  mutate(
    
    R2_DST = R2_DST * 100,
    R2_DI = R2_DI * 100,
    
    Signifikant_DST = ifelse(
      p_DST < 0.05,
      "Ja",
      "Nej"
    ),
    
    Signifikant_DI = ifelse(
      p_DI < 0.05,
      "Ja",
      "Nej"
    )
  )


# AFRUND

sammenligning <- sammenligning %>%
  mutate(
    R2_DST = round(R2_DST, 2),
    R2_DI = round(R2_DI, 2),
    Koefficient_DST = round(Koefficient_DST, 3),
    Koefficient_DI = round(Koefficient_DI, 3),
    p_DST = round(p_DST, 4),
    p_DI = round(p_DI, 4)
  )

sammenligning


#Lave en tabel der pænere med Claude



install.packages("gt")
library(gt)


navy   <- "#1F3A5F"
groen  <- "#1B7F4B"
graa   <- "#8A8F98"
lys    <- "#F3F6FA"

fmt_p <- function(x) {
  ifelse(x < 0.001, "<0,001",
         formatC(x, format = "f", digits = 3, decimal.mark = ","))
}

sammenligning|>
  gt() |>
  
  # Titel og overskrifter
  tab_header(
    title    = md("**Forklaringsgrad og signifikans fordelt på formål**"),
    subtitle = "R² i procent og p-værdier, sammenligning af DST og DI"
  ) |>
  cols_label(
    R2_DST = "DST", R2_DI = "DI",
    p_DST  = "DST", p_DI  = "DI",
    Signifikant_DST = "DST", Signifikant_DI = "DI"
  ) |>
  tab_spanner("R² (%)",           c(R2_DST, R2_DI),                 gather = FALSE) |>
  tab_spanner("p-værdi",          c(p_DST, p_DI),                   gather = FALSE) |>
  tab_spanner("Signifikant (5 %)", c(Signifikant_DST, Signifikant_DI), gather = FALSE) |>
  
  # Formatering af tal
  fmt_number(c(R2_DST, R2_DI), decimals = 2, dec_mark = ",", sep_mark = ".") |>
  fmt(c(p_DST, p_DI), fns = fmt_p) |>
  
  # Justering og bredder
  cols_align("left",   Formål) |>
  cols_align("right",  c(R2_DST, R2_DI, p_DST, p_DI)) |>
  cols_align("center", c(Signifikant_DST, Signifikant_DI)) |>
  cols_width(
    Formål ~ px(300),
    c(R2_DST, R2_DI, p_DST, p_DI) ~ px(80),
    c(Signifikant_DST, Signifikant_DI) ~ px(80)
  ) |>
  
  # Farvet Ja / Nej
  tab_style(
    style = cell_text(color = groen, weight = "bold"),
    locations = list(
      cells_body(Signifikant_DST, rows = Signifikant_DST == "Ja"),
      cells_body(Signifikant_DI,  rows = Signifikant_DI  == "Ja")
    )
  ) |>
  tab_style(
    style = cell_text(color = graa),
    locations = list(
      cells_body(Signifikant_DST, rows = Signifikant_DST == "Nej"),
      cells_body(Signifikant_DI,  rows = Signifikant_DI  == "Nej")
    )
  ) |>
  
  # Lodrette skillelinjer mellem grupperne
  tab_style(
    style = cell_borders(sides = "left", color = "#D5DBE3", weight = px(1)),
    locations = list(
      cells_body(c(R2_DST, p_DST, Signifikant_DST)),
      cells_column_labels(c(R2_DST, p_DST, Signifikant_DST))
    )
  ) |>
  
  # Kolonneoverskrifter og spanners
  tab_style(
    style = list(cell_text(color = navy, weight = "bold"), cell_fill(color = lys)),
    locations = list(cells_column_labels(), cells_column_spanners())
  ) |>
  
  # Note
  tab_source_note("Note: DST: Danmarks Statistik; DI: Dansk Industri. Signifikans vurderet på 5 %-niveau (p < 0,05).") |>
  
  # Overordnet udseende
  opt_table_font(font = c("Calibri", "Arial", "Helvetica")) |>
  tab_options(
    table.font.size                     = px(14),
    table.width                         = px(780),
    heading.align                       = "left",
    heading.title.font.size             = px(20),
    heading.subtitle.font.size          = px(13),
    heading.border.bottom.style         = "none",
    table.border.top.color              = navy,
    table.border.top.width              = px(3),
    table.border.bottom.color           = navy,
    table.border.bottom.width           = px(2),
    column_labels.border.top.style      = "none",
    column_labels.border.bottom.color   = navy,
    column_labels.border.bottom.width   = px(2),
    table_body.hlines.color             = "#E8ECF1",
    table_body.border.bottom.color      = navy,
    table_body.border.bottom.width      = px(2),
    data_row.padding                    = px(7),
    source_notes.font.size              = px(11),
    source_notes.padding                = px(8)
  ) -> tabel

tabel


# ============================================================
# GRAF – BOLIGUDSTYR OG HUSHOLDNINGSTJENESTER
# ============================================================

# Vi vælger boligudstyr og husholdningstjenester,
# fordi DI har den højeste R² blandt alle 30 regressioner.


# LAV DATA TIL GRAFEN

boligudstyr <- reg_data %>%
  select(
    aar,
    kvartal,
    `CPF Boligudstyr, husholdningstjenester mv.`,
    DST_FTI,
    DI_FTI
  ) %>%
  rename(
    realvaekst =
      `CPF Boligudstyr, husholdningstjenester mv.`
  ) %>%
  mutate(
    tid = aar + (kvartal - 1) / 4
  )


# KONTROLLER DATA

head(boligudstyr)

tail(boligudstyr)

sum(is.na(boligudstyr$realvaekst))


# ============================================================
# FIND SKALERING
# ============================================================

# Realvækst og forbrugertillid har forskellige akser.
# Derfor finder vi en skalering, så de kan vises sammen.

skalering <- max(
  abs(c(
    boligudstyr$DST_FTI,
    boligudstyr$DI_FTI
  )),
  na.rm = TRUE
) /
  max(
    abs(boligudstyr$realvaekst),
    na.rm = TRUE
  )


# ============================================================
# GRAF
# ============================================================

ggplot(
  boligudstyr,
  aes(x = tid)
) +
  
  # Søjler = årlig realvækst
  geom_col(
    aes(
      y = realvaekst * skalering,
      fill = "Årlig realvækst i boligudstyr (højre akse)"
    ),
    width = 0.18
  ) +
  
  # DST
  geom_line(
    aes(
      y = DST_FTI,
      color = "DST's forbrugertillidsindikator"
    ),
    linewidth = 1.1
  ) +
  
  # DI
  geom_line(
    aes(
      y = DI_FTI,
      color = "DI's forbrugertillidsindikator"
    ),
    linewidth = 1.1
  ) +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    color = "grey50",
    linewidth = 0.5
  ) +
  
  
  # FARVER
  
  scale_fill_manual(
    values = c(
      "Årlig realvækst i boligudstyr (højre akse)" =
        "deepskyblue3"
    ),
    name = NULL
  ) +
  
  scale_color_manual(
    values = c(
      "DST's forbrugertillidsindikator" = "green4",
      "DI's forbrugertillidsindikator" = "red2"
    ),
    name = NULL
  ) +
  
  
  # Y-AKSER
  
  scale_y_continuous(
    name = "Forbrugertillid (nettotal)",
    
    sec.axis = sec_axis(
      ~ . / skalering,
      name = "Årlig realvækst (%)"
    )
  ) +
  
  
  # X-AKSE
  
  scale_x_continuous(
    breaks = seq(
      2000,
      2026,
      by = 2
    )
  ) +
  
  
  # TITEL
  
  labs(
    title =
      "Boligudstyrets realvækst følger forbrugertillidens op- og nedture",
    
    subtitle =
      "DST og DI sammenholdt med årlig realvækst i boligudstyr og husholdningstjenester, 2000 Q1–2026 Q2",
    
    x = NULL,
    
    caption =
      "Kilde: Danmarks Statistik, NKHC021 og FORV1, egne beregninger"
  ) +
  
  
  # DESIGN
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 25)
    ),
    
    axis.title.y = element_text(
      size = 10,
      face = "bold"
    ),
    
    axis.title.y.right = element_text(
      size = 10,
      face = "bold"
    ),
    
    axis.text.x = element_text(
      size = 9
    ),
    
    panel.grid.minor = element_blank(),
    
    legend.position = "bottom",
    legend.justification = "left",
    legend.box = "vertical",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 15)
    ),
    
    plot.margin = margin(
      20,
      30,
      20,
      30
    )
  )


# ============================================================
# EKSTRA ANALYSE
# FORUDSIG Q3 OG Q4 2026
#
# BOLIGUDSTYR OG HUSHOLDNINGSTJENESTER
# ============================================================


# ============================================================
# 1. DST - FORUDSIG Q3 OG Q4 2026
# ============================================================

DST_prognose <- DST %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  arrange(
    aar,
    kvartal
  ) %>%
  mutate(
    tid = 1:n()
  )


# Simpel lineær regression over tid

model_DST_tid <- lm(
  DST_FTI ~ tid,
  data = DST_prognose
)


# Se modellen

summary(model_DST_tid)


# Find sidste tidspunkt

sidste_tid_DST <- max(DST_prognose$tid)


# Lav Q3 og Q4

nye_DST <- data.frame(
  tid = c(
    sidste_tid_DST + 1,
    sidste_tid_DST + 2
  )
)


# Forudsig DST

DST_estimat <- predict(
  model_DST_tid,
  newdata = nye_DST
)


DST_estimat


# Saml estimaterne

DST_2026_estimat <- data.frame(
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  DST_FTI = as.numeric(DST_estimat)
)


DST_2026_estimat



# ============================================================
# 2. DI - FORUDSIG Q3 OG Q4 2026
# ============================================================

DI_prognose <- DI %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  arrange(
    aar,
    kvartal
  ) %>%
  mutate(
    tid = 1:n()
  )


# Simpel lineær regression over tid

model_DI_tid <- lm(
  DI_FTI ~ tid,
  data = DI_prognose
)


# Se modellen

summary(model_DI_tid)


# Find sidste tidspunkt

sidste_tid_DI <- max(DI_prognose$tid)


# Lav Q3 og Q4

nye_DI <- data.frame(
  tid = c(
    sidste_tid_DI + 1,
    sidste_tid_DI + 2
  )
)


# Forudsig DI

DI_estimat <- predict(
  model_DI_tid,
  newdata = nye_DI
)


DI_estimat


# Saml estimaterne

DI_2026_estimat <- data.frame(
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  DI_FTI = as.numeric(DI_estimat)
)


DI_2026_estimat



# ============================================================
# EKSTRA ANALYSE:
# Q3 OG Q4 2026
# BOLIGUDSTYR OG HUSHOLDNINGSTJENESTER
# ============================================================


# ============================================================
# 1. FORUDSIG DST Q3 OG Q4 2026
# ============================================================

DST_prognose <- DST %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  arrange(aar, kvartal) %>%
  mutate(
    tid = 1:n()
  )


model_DST_tid <- lm(
  DST_FTI ~ tid,
  data = DST_prognose
)

summary(model_DST_tid)


sidste_tid_DST <- max(DST_prognose$tid)


nye_DST <- data.frame(
  tid = c(
    sidste_tid_DST + 1,
    sidste_tid_DST + 2
  )
)


DST_estimat <- predict(
  model_DST_tid,
  newdata = nye_DST
)


DST_2026_estimat <- data.frame(
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  DST_FTI = as.numeric(DST_estimat)
)


DST_2026_estimat



# ============================================================
# 2. FORUDSIG DI Q3 OG Q4 2026
# ============================================================

DI_prognose <- DI %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  arrange(aar, kvartal) %>%
  mutate(
    tid = 1:n()
  )


model_DI_tid <- lm(
  DI_FTI ~ tid,
  data = DI_prognose
)

summary(model_DI_tid)


sidste_tid_DI <- max(DI_prognose$tid)


nye_DI <- data.frame(
  tid = c(
    sidste_tid_DI + 1,
    sidste_tid_DI + 2
  )
)


DI_estimat <- predict(
  model_DI_tid,
  newdata = nye_DI
)


DI_2026_estimat <- data.frame(
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  DI_FTI = as.numeric(DI_estimat)
)


DI_2026_estimat



# ============================================================
# 3. FORUDSIG FORBRUGSNIVEAU FOR BOLIGUDSTYR
# Q3 OG Q4 2026
# ============================================================

boligudstyr_prognose <- forbrug_raw2 %>%
  filter(
    Formål == "CPF Boligudstyr, husholdningstjenester mv.",
    aar >= 1999,
    aar < 2026 | kvartal <= 2
  ) %>%
  arrange(aar, kvartal) %>%
  mutate(
    tid = 1:n()
  )


model_boligudstyr_tid <- lm(
  Værdi ~ tid,
  data = boligudstyr_prognose
)

summary(model_boligudstyr_tid)


sidste_tid_boligudstyr <- max(
  boligudstyr_prognose$tid
)


nye_boligudstyr <- data.frame(
  tid = c(
    sidste_tid_boligudstyr + 1,
    sidste_tid_boligudstyr + 2
  )
)


boligudstyr_estimat <- predict(
  model_boligudstyr_tid,
  newdata = nye_boligudstyr
)


boligudstyr_2026_estimat <- data.frame(
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  Værdi = as.numeric(boligudstyr_estimat)
)


boligudstyr_2026_estimat



# ============================================================
# 4. LAV DATA TIL REALVÆKST
# ============================================================

# Vi starter i 1999, fordi 1999 bruges til at beregne
# årlig realvækst fra 2000 Q1.

boligudstyr_graf <- forbrug_raw2 %>%
  filter(
    Formål == "CPF Boligudstyr, husholdningstjenester mv.",
    aar >= 1999,
    aar < 2026 | kvartal <= 2
  ) %>%
  select(
    aar,
    kvartal,
    Værdi
  ) %>%
  arrange(
    aar,
    kvartal
  )



# ============================================================
# 5. TILFØJ ESTIMERET Q3 OG Q4 2026
# ============================================================

boligudstyr_graf <- bind_rows(
  boligudstyr_graf,
  boligudstyr_2026_estimat
) %>%
  arrange(
    aar,
    kvartal
  )



# ============================================================
# 6. BEREGN ÅRLIG REALVÆKST
# ============================================================

# lag(Værdi, 4) sammenligner med samme kvartal året før.

boligudstyr_graf <- boligudstyr_graf %>%
  mutate(
    vaekst =
      (Værdi / lag(Værdi, 4) - 1) * 100
  ) %>%
  filter(
    aar >= 2000
  )


tail(boligudstyr_graf)



# ============================================================
# 7. VIS KUN ESTIMERET REALVÆKST Q3 OG Q4 2026
# ============================================================

boligudstyr_vaekst_estimat <- boligudstyr_graf %>%
  filter(
    aar == 2026,
    kvartal %in% c(3, 4)
  ) %>%
  select(
    aar,
    kvartal,
    Værdi,
    vaekst
  )


boligudstyr_vaekst_estimat

# ============================================================
# 8. SAMLET PROGNOSETABEL
# ============================================================

prognose_Q3_Q4 <- data.frame(
  
  aar = c(2026, 2026),
  kvartal = c(3, 4),
  
  DST_estimeret =
    as.numeric(DST_estimat),
  
  DI_estimeret =
    as.numeric(DI_estimat),
  
  Boligudstyr_niveau_estimeret =
    as.numeric(boligudstyr_estimat),
  
  Realvaekst_estimeret_pct =
    boligudstyr_vaekst_estimat$vaekst
)


prognose_Q3_Q4

# ============================================================
# 9. SAML DST MED FAKTISKE + ESTIMEREDE DATA
# ============================================================

DST_hele <- DST %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  select(
    aar,
    kvartal,
    DST_FTI
  ) %>%
  bind_rows(
    DST_2026_estimat
  ) %>%
  arrange(
    aar,
    kvartal
  )



# ============================================================
# 10. SAML DI MED FAKTISKE + ESTIMEREDE DATA
# ============================================================

DI_hele <- DI %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 2
  ) %>%
  select(
    aar,
    kvartal,
    DI_FTI
  ) %>%
  bind_rows(
    DI_2026_estimat
  ) %>%
  arrange(
    aar,
    kvartal
  )



# ============================================================
# 11. SAMLET GRAFDATA
# ============================================================

graf_samlet <- boligudstyr_graf %>%
  left_join(
    DST_hele,
    by = c("aar", "kvartal")
  ) %>%
  left_join(
    DI_hele,
    by = c("aar", "kvartal")
  ) %>%
  arrange(
    aar,
    kvartal
  ) %>%
  mutate(
    tid = 1:n(),
    
    estimat = ifelse(
      aar == 2026 & kvartal >= 3,
      "Estimat",
      "Faktisk"
    )
  )


tail(graf_samlet)



# Q2 medtages her, så de stiplede linjer
# starter ved sidste faktiske observation.

graf_estimat <- graf_samlet %>%
  filter(
    aar == 2026,
    kvartal >= 2
  )



# ============================================================
# 12. SAMLET GRAF
# ============================================================

ggplot(
  graf_samlet,
  aes(x = tid)
) +
  
  # FAKTISK REALVÆKST
  geom_col(
    data = graf_samlet %>%
      filter(estimat == "Faktisk"),
    
    aes(
      y = vaekst * 3,
      fill = "Faktisk årlig realvækst"
    ),
    
    width = 0.75
  ) +
  
  
  # ESTIMERET REALVÆKST
  geom_col(
    data = graf_samlet %>%
      filter(estimat == "Estimat"),
    
    aes(
      y = vaekst * 3,
      fill = "Estimeret årlig realvækst"
    ),
    
    width = 0.75
  ) +
  
  
  # FAKTISK DST
  geom_line(
    data = graf_samlet %>%
      filter(estimat == "Faktisk"),
    
    aes(
      y = DST_FTI,
      color = "DST"
    ),
    
    linewidth = 1.1
  ) +
  
  
  # ESTIMERET DST
  geom_line(
    data = graf_estimat,
    
    aes(
      y = DST_FTI,
      color = "DST"
    ),
    
    linewidth = 1.1,
    linetype = "dashed"
  ) +
  
  
  # FAKTISK DI
  geom_line(
    data = graf_samlet %>%
      filter(estimat == "Faktisk"),
    
    aes(
      y = DI_FTI,
      color = "DI"
    ),
    
    linewidth = 1.1
  ) +
  
  
  # ESTIMERET DI
  geom_line(
    data = graf_estimat,
    
    aes(
      y = DI_FTI,
      color = "DI"
    ),
    
    linewidth = 1.1,
    linetype = "dashed"
  ) +
  
  
  # NUL-LINJE
  geom_hline(
    yintercept = 0,
    color = "grey50",
    linewidth = 0.5
  ) +
  
  
  # MARKER STARTEN PÅ ESTIMATER
  geom_vline(
    xintercept =
      min(
        graf_samlet$tid[
          graf_samlet$estimat == "Estimat"
        ]
      ) - 0.5,
    
    linetype = "dotted",
    color = "grey40",
    linewidth = 0.7
  ) +
  
  
  # FARVER
  scale_fill_manual(
    values = c(
      "Faktisk årlig realvækst" =
        "deepskyblue3",
      
      "Estimeret årlig realvækst" =
        "lightblue"
    ),
    name = NULL
  ) +
  
  
  scale_color_manual(
    values = c(
      "DST" = "grey30",
      "DI" = "orange2"
    ),
    name = NULL
  ) +
  
  
  # AKSER
  scale_y_continuous(
    name = "Forbrugertillid (nettotal)",
    
    sec.axis = sec_axis(
      ~ . / 3,
      name = "Årlig realvækst (%)"
    )
  ) +
  
  
  scale_x_continuous(
    breaks = seq(
      1,
      nrow(graf_samlet),
      by = 8
    ),
    
    labels = graf_samlet$aar[
      seq(
        1,
        nrow(graf_samlet),
        by = 8
      )
    ]
  ) +
  
  
  labs(
    title =
      "DI forklarer realvæksten i boligudstyr bedre end DST",
    
    subtitle =
      "Årlig realvækst i boligudstyr og husholdningstjenester sammenholdt med DST og DI",
    
    x = NULL,
    
    caption =
      "Kilde: Danmarks Statistik, NKHC021 og FORV1. Egne beregninger. Stiplede linjer og lyse søjler viser modelbaserede estimater for Q3-Q4 2026."
  ) +
  
  
  theme_minimal(base_size = 12) +
  
  
  theme(
    
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 25)
    ),
    
    axis.title.y = element_text(
      size = 10,
      face = "bold"
    ),
    
    axis.title.y.right = element_text(
      size = 10,
      face = "bold"
    ),
    
    panel.grid.minor =
      element_blank(),
    
    legend.position =
      "bottom",
    
    legend.justification =
      "left",
    
    legend.box =
      "vertical",
    
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 15)
    )
  )
