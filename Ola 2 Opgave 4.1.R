#4.1 – Illustration af forbrugertillid 

#Hent data for forbrugertillid undersøgelsen fra januar 1996 til i dag og omregn jeres data til kvartaler. 
#Lav en grafisk illustration af jeres omregnede data for DST’s forbrugertillidsindikator og kommentér på, hvornår de danske forbrugere er mest og mindst optimistiske.

#Vi starter med at hente datasættet fra DST og indlæser det i R

# ------------------------------------------------------------
# 1. INDLÆS PAKKER
# ------------------------------------------------------------

library(dkstat)
library(tidyverse)
library(ggplot2)


# ------------------------------------------------------------
# 2. HENT METADATA FRA DANMARKS STATISTIK
# ------------------------------------------------------------

Ftillid_meta <- dst_meta(
  table = "FORV1",
  lang = "da"
)

# Se hvilke variable tabellen indeholder
Ftillid_meta$variables


# ------------------------------------------------------------
# 3. LAV QUERY
# ------------------------------------------------------------

# "*" betyder, at vi henter:
# - alle indikatorer
# - alle tilgængelige måneder

Ftillid_query <- list(
  INDIKATOR = "*",
  TID = "*"
)


# ------------------------------------------------------------
# 4. HENT DATA FRA DANMARKS STATISTIK
# ------------------------------------------------------------

Ftillid <- dst_get_data(
  table = "FORV1",
  query = Ftillid_query,
  lang = "da"
)


# ------------------------------------------------------------
# 5. UNDERSØG DATASÆTTET
# ------------------------------------------------------------

summary(Ftillid)

str(Ftillid)

names(Ftillid)

# Se hvilke indikatorer der findes
unique(Ftillid$INDIKATOR)


# ------------------------------------------------------------
# 6. GIV KOLONNERNE NEMMERE NAVNE
# ------------------------------------------------------------

Ftillid <- Ftillid %>%
  rename(
    indikator = INDIKATOR,
    maaned = TID,
    vaerdi = value
  )


# Se indikatorerne igen
unique(Ftillid$indikator)


# ------------------------------------------------------------
# 7. GØR VÆRDI TIL NUMERISK
# ------------------------------------------------------------

Ftillid <- Ftillid %>%
  mutate(
    vaerdi = as.numeric(vaerdi)
  )


# ------------------------------------------------------------
# 8. KONTROLLER NA-VÆRDIER
# ------------------------------------------------------------

# Hvor mange NA-værdier findes?
sum(is.na(Ftillid$vaerdi))

# Se hvor NA-værdierne ligger
Ftillid[
  which(is.na(Ftillid$vaerdi)),
]


# ------------------------------------------------------------
# 9. VÆLG KUN FORBRUGERTILLIDSINDIKATOREN
# ------------------------------------------------------------

FTI <- Ftillid %>%
  filter(
    indikator == "F1 Forbrugertillidsindikatoren"
  )


# Kontroller at vi har observationer
nrow(FTI)

summary(FTI)


# ------------------------------------------------------------
# 10. LAV ÅR OG MÅNED
# ------------------------------------------------------------

# TID står fx som:
# 2026M07
# 2026M08
# 2026M09

FTI <- FTI %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),
    mdr = as.numeric(substr(maaned, 6, 7))
  )


# ------------------------------------------------------------
# 11. BEHOLD DATA FRA JANUAR 1996 TIL I DAG
# ------------------------------------------------------------

FTI <- FTI %>%
  filter(
    aar >= 1996
  )


# ------------------------------------------------------------
# 12. KONTROLLER AT SEPTEMBER 2026 ER KOMMET MED
# ------------------------------------------------------------

FTI %>%
  filter(
    aar == 2026
  )

# Her skal 2026M09 nu være med


# ------------------------------------------------------------
# 13. INDDEL MÅNEDERNE I KVARTALER
# ------------------------------------------------------------

FTI <- FTI %>%
  mutate(
    kvartal = ifelse(mdr <= 3, 1,
                     ifelse(mdr <= 6, 2,
                            ifelse(mdr <= 9, 3, 4)))
  )


# ------------------------------------------------------------
# 14. KONTROLLER ANTAL MÅNEDER I HVERT KVARTAL
# ------------------------------------------------------------

Kontrol <- FTI %>%
  group_by(aar, kvartal) %>%
  summarise(
    antal = n(),
    .groups = "drop"
  )

Kontrol

# Kontroller specifikt 2026
Kontrol %>%
  filter(aar == 2026)

# 2026 Q3 skal nu have antal = 3
# fordi juli + august + september er med


# ------------------------------------------------------------
# 15. OMREGN MÅNEDSDATA TIL KVARTALSDATA
# ------------------------------------------------------------

# Vi tager gennemsnittet af de tre måneder
# i hvert kvartal

FTI_kvartal <- FTI %>%
  group_by(aar, kvartal) %>%
  summarise(
    tillid = mean(vaerdi, na.rm = TRUE),
    antal = n(),
    .groups = "drop"
  )


# Se resultatet
FTI_kvartal


# ------------------------------------------------------------
# 16. BEHOLD KUN HELE KVARTALER
# ------------------------------------------------------------

# Et helt kvartal skal indeholde 3 måneder

FTI_kvartal <- FTI_kvartal %>%
  filter(
    antal == 3
  )


# ------------------------------------------------------------
# 17. LAV TIDSVARIABEL TIL GRAFEN
# ------------------------------------------------------------


FTI_kvartal <- FTI_kvartal %>%
  mutate(
    tid = aar + (kvartal - 1) / 4
  )


# ------------------------------------------------------------
# 18. KONTROLLER DE SENESTE KVARTALER
# ------------------------------------------------------------

tail(FTI_kvartal)

# Se kun 2026
FTI_kvartal %>%
  filter(
    aar == 2026
  )

# Her skal 2026 Q3 nu være med


# ------------------------------------------------------------
# 19. FIND DET MEST OPTIMISTISKE KVARTAL
# ------------------------------------------------------------

max(FTI_kvartal$tillid)

mest <- FTI_kvartal[
  which(
    FTI_kvartal$tillid == max(FTI_kvartal$tillid)
  ),
]

mest


# ------------------------------------------------------------
# 20. FIND DET MINDST OPTIMISTISKE KVARTAL
# ------------------------------------------------------------

min(FTI_kvartal$tillid)

mindst <- FTI_kvartal[
  which(
    FTI_kvartal$tillid == min(FTI_kvartal$tillid)
  ),
]

mindst


# ============================================================
# 21. GRAF
# ============================================================

ggplot(
  FTI_kvartal,
  aes(x = tid, y = tillid)
) +
  
  # Forbrugertillid
  geom_line(
    color = "grey40",
    linewidth = 1.4
  ) +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    color = "grey30",
    linewidth = 0.5
  ) +
  
  # Mest optimistiske punkt
  geom_point(
    data = mest,
    aes(x = tid, y = tillid),
    color = "darkgreen",
    size = 4
  ) +
  
  # Mindst optimistiske punkt
  geom_point(
    data = mindst,
    aes(x = tid, y = tillid),
    color = "firebrick",
    size = 4
  ) +
  
  # Tekst ved mest optimistiske
  annotate(
    "text",
    x = mest$tid,
    y = mest$tillid + 3,
    label = paste(
      "Mest optimistisk:",
      mest$aar,
      "Q", mest$kvartal,
      "\nNettotal:", round(mest$tillid, 1)
    ),
    color = "darkgreen",
    fontface = "bold",
    size = 3.5
  ) +
  
  # Tekst ved mindst optimistiske
  annotate(
    "text",
    x = mindst$tid,
    y = mindst$tillid - 3,
    label = paste(
      "Mindst optimistisk:",
      mindst$aar,
      "Q", mindst$kvartal,
      "\nNettotal:", round(mindst$tillid, 1)
    ),
    color = "firebrick",
    fontface = "bold",
    size = 3.5
  ) +
  
  # X-akse
  scale_x_continuous(
    breaks = seq(1996, 2026, 2),
    limits = c(1996, 2026.6),
    expand = c(0, 0)
  ) +
  
  # Y-akse
  scale_y_continuous(
    breaks = seq(-35, 20, 5),
    limits = c(-38, 18)
  ) +
  
  # Overskrifter
  labs(
    title = "Udviklingen i danskernes forbrugertillid",
    subtitle = "DST's forbrugertillidsindikator – kvartalsgennemsnit fra 1996 til 2026 Q3",
    x = NULL,
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik, FORV1"
  ) +
  
  # Design
  theme_classic() +
  
  theme(
    
    plot.title = element_text(
      size = 17,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      margin = margin(b = 20)
    ),
    
    axis.title.y = element_text(
      size = 11,
      face = "bold"
    ),
    
    axis.text.x = element_text(
      size = 9
    ),
    
    axis.text.y = element_text(
      size = 9
    ),
    
    # Kun vandrette hjælpelinjer
    panel.grid.major.y = element_line(
      color = "grey80",
      linewidth = 0.5
    ),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Kilde
    plot.caption = element_text(
      hjust = 0,
      size = 9,
      face = "italic",
      margin = margin(t = 20)
    ),
    
    plot.margin = margin(
      t = 15,
      r = 25,
      b = 10,
      l = 15
    )
  )


#Graf 2

ggplot(
  FTI_kvartal,
  aes(x = tid, y = tillid)
) +
  
  # FORBRUGERTILLID
  geom_line(
    color = "grey40",
    linewidth = 1.4
  ) +
  
  # NUL-LINJE
  geom_hline(
    yintercept = 0,
    color = "grey30",
    linewidth = 0.5
  ) +
  
  # MEST OPTIMISTISKE PUNKT
  geom_point(
    data = mest,
    aes(x = tid, y = tillid),
    color = "darkgreen",
    size = 4
  ) +
  
  # MINDST OPTIMISTISKE PUNKT
  geom_point(
    data = mindst,
    aes(x = tid, y = tillid),
    color = "firebrick",
    size = 4
  ) +
  
  # TEKST VED MEST OPTIMISTISKE
  annotate(
    "text",
    x = mest$tid,
    y = mest$tillid + 3,
    label = paste(
      "Mest optimistisk:",
      mest$aar,
      "K", mest$kvartal,
      "\nNettotal:", round(mest$tillid, 1)
    ),
    color = "darkgreen",
    fontface = "bold",
    size = 3.5
  ) +
  
  # TEKST VED MINDST OPTIMISTISKE
  annotate(
    "text",
    x = mindst$tid,
    y = mindst$tillid - 3,
    label = paste(
      "Mindst optimistisk:",
      mindst$aar,
      "K", mindst$kvartal,
      "\nNettotal:", round(mindst$tillid, 1)
    ),
    color = "firebrick",
    fontface = "bold",
    size = 3.5
  ) +
  
  # X-AKSE
  scale_x_continuous(
    breaks = seq(1996, 2026, 2),
    limits = c(1996, 2026.6),
    expand = c(0, 0)
  ) +
  
  # Y-AKSE
  scale_y_continuous(
    breaks = seq(-35, 20, 5),
    limits = c(-38, 18)
  ) +
  
  # OVERSKRIFTER OG KILDE
  labs(
    title = "Udviklingen i danskernes forbrugertillid",
    subtitle = "DST's forbrugertillidsindikator – kvartalsgennemsnit fra 1996 til 2026 Q3",
    x = "Årstal",
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik, FORV1: Forbrugerforventninger (nettotal) efter indikator"
  ) +
  
  # DESIGN
  theme_classic() +
  
  theme(
    
    # OVERSKRIFT
    plot.title = element_text(
      size = 17,
      face = "bold"
    ),
    
    # UNDEROVERSKRIFT
    plot.subtitle = element_text(
      size = 11,
      margin = margin(b = 20)
    ),
    
    # X-AKSE OVERSKRIFT
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 10)
    ),
    
    # Y-AKSE OVERSKRIFT
    axis.title.y = element_text(
      size = 11,
      face = "bold"
    ),
    
    # ÅRSTAL PÅ X-AKSEN
    axis.text.x = element_text(
      size = 9
    ),
    
    # TAL PÅ Y-AKSEN
    axis.text.y = element_text(
      size = 9
    ),
    
    # KUN VANDRETTE HJÆLPELINJER
    panel.grid.major.y = element_line(
      color = "grey80",
      linewidth = 0.5
    ),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    # KILDE
    plot.caption = element_text(
      hjust = 0,
      size = 9,
      face = "italic",
      margin = margin(t = 20)
    ),
    
    # LUFT OMKRING GRAFEN
    plot.margin = margin(
      t = 15,
      r = 25,
      b = 10,
      l = 15
    )
  )

#graf 3

ggplot(
  FTI_kvartal,
  aes(x = tid, y = tillid)
) +
  
  # FORBRUGERTILLID - BLÅ LINJE
  geom_line(
    color = "steelblue4",
    linewidth = 1.4
  ) +
  
  # NUL-LINJE
  geom_hline(
    yintercept = 0,
    color = "grey30",
    linewidth = 0.5
  ) +
  
  # MEST OPTIMISTISKE PUNKT
  geom_point(
    data = mest,
    aes(x = tid, y = tillid),
    color = "black",
    size = 4
  ) +
  
  # MINDST OPTIMISTISKE PUNKT
  geom_point(
    data = mindst,
    aes(x = tid, y = tillid),
    color = "black",
    size = 4
  ) +
  
  # TEKST VED MEST OPTIMISTISKE
  # Rykket tættere på punktet
  annotate(
    "text",
    x = mest$tid,
    y = mest$tillid + 1.5,
    label = paste(
      "Mest optimistisk:",
      mest$aar,
      "Q", mest$kvartal,
      "\nNettotal:", round(mest$tillid, 1)
    ),
    color = "darkgreen",
    fontface = "bold",
    size = 3.5,
    vjust = 0
  ) +
  
  # TEKST VED MINDST OPTIMISTISKE
  # Rykket tættere på punktet
  annotate(
    "text",
    x = mindst$tid,
    y = mindst$tillid - 1,
    label = paste(
      "Mindst optimistisk:",
      mindst$aar,
      "Q", mindst$kvartal,
      "\nNettotal:", round(mindst$tillid, 1)
    ),
    color = "red",
    fontface = "bold",
    size = 3.5,
    vjust = 1
  ) +
  
  # X-AKSE
  scale_x_continuous(
    breaks = seq(1996, 2026, 2),
    limits = c(1996, 2026.6),
    expand = c(0, 0)
  ) +
  
  # Y-AKSE
  scale_y_continuous(
    breaks = seq(-35, 20, 5),
    limits = c(-38, 18)
  ) +
  
  # OVERSKRIFTER OG KILDE
  labs(
    title = "Udviklingen i danskernes forbrugertillid",
    subtitle = "DST's forbrugertillidsindikator – kvartalsgennemsnit fra 1996 til 2026 Q3",
    x = "Årstal",
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik, FORV1: Forbrugerforventninger (nettotal) efter indikator"
  ) +
  
  # DESIGN
  theme_classic() +
  
  theme(
    
    # OVERSKRIFT
    plot.title = element_text(
      size = 17,
      face = "bold"
    ),
    
    # UNDEROVERSKRIFT
    plot.subtitle = element_text(
      size = 11,
      margin = margin(b = 20)
    ),
    
    # X-AKSE OVERSKRIFT
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 10)
    ),
    
    # Y-AKSE OVERSKRIFT
    axis.title.y = element_text(
      size = 11,
      face = "bold"
    ),
    
    # ÅRSTAL PÅ X-AKSEN
    axis.text.x = element_text(
      size = 9
    ),
    
    # TAL PÅ Y-AKSEN
    axis.text.y = element_text(
      size = 9
    ),
    
    # KUN VANDRETTE HJÆLPELINJER
    panel.grid.major.y = element_line(
      color = "grey80",
      linewidth = 0.5
    ),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    # KILDE
    plot.caption = element_text(
      hjust = 0,
      size = 9,
      face = "italic",
      margin = margin(t = 20)
    ),
    
    # LUFT OMKRING GRAFEN
    plot.margin = margin(
      t = 15,
      r = 25,
      b = 10,
      l = 15
    )
  )
