#Opgave 4.2 – Gennemsnit af underspørgsmål 
#Beregn gennemsnittet for underspørgsmålet ”Set i lyset af den økonomiske situation, mener du, at 
#det for øjeblikket er fordelagtigt at anskaffe større forbrugsgoder som fjernsyn, vaskemaskine eller 
#lignende, eller er det bedre at vente?” for perioden 1. kvartal 2000 til og med 3. kvartal 2023. 
#Vurdér jeres resultat set i forhold til spørgsmålet og svarmulighederne. (Hint: giver resultatet analytisk mening?)


library(dkstat)
library(tidyverse)



# OPGAVE 4.2 – GENNEMSNIT AF UNDERSPØRGSMÅL F9




# 1. VÆLG F9
# Spørgsmålet om det er fordelagtigt at anskaffe
# større forbrugsgoder for øjeblikket

F9 <- Ftillid %>%
  filter(
    indikator == "F9 Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket"
  )


# Kontroller at vi har fået data
nrow(F9)
head(F9)



# 2. LAV ÅR OG MÅNED


F9 <- F9 %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),
    mdr = as.numeric(substr(maaned, 6, 7))
  )



# 3. INDEL MÅNEDERNE I KVARTALER


F9 <- F9 %>%
  mutate(
    kvartal = ifelse(
      mdr <= 3, 1,
      ifelse(
        mdr <= 6, 2,
        ifelse(
          mdr <= 9, 3, 4
        )
      )
    )
  )



# 4. BEHOLD DATA FRA 2000 OG FREM


F9 <- F9 %>%
  filter(aar >= 2000)



# 5. BEREGN GENNEMSNIT FOR HVERT KVARTAL


F9_kvartal <- F9 %>%
  group_by(aar, kvartal) %>%
  summarise(
    vaerdi = mean(vaerdi, na.rm = TRUE),
    .groups = "drop"
  )



# 6. KONTROLLER FØRSTE OG SENESTE KVARTAL


head(F9_kvartal)

tail(F9_kvartal)



# 7. BEREGN GENNEMSNITTET FOR HELE PERIODEN


gennemsnit_F9 <- mean(F9_kvartal$vaerdi, na.rm = TRUE)

gennemsnit_F9




library(ggplot2)
library(dplyr)

# Lav periode til grafen
F9_kvartal <- F9_kvartal %>%
  mutate(
    periode = aar + (kvartal - 1) / 4
  )



#graf 1

ggplot(F9_graf, aes(x = periode, y = vaerdi)) +
  
  # Tynd linje mellem kvartalerne
  geom_line(
    color = "lightblue",
    linewidth = 0.7
  ) +
  
  # Punkt for hvert kvartalsgennemsnit
  geom_point(
    color = "steelblue",
    size = 2.3
  ) +
  
  # Neutral linje ved 0
  geom_hline(
    yintercept = 0,
    color = "grey40",
    linewidth = 0.6
  ) +
  
  # Samlet gennemsnit
  geom_hline(
    yintercept = gennemsnit_F9,
    color = "red3",
    linetype = "dashed",
    linewidth = 1
  ) +
  
  # -------------------------------------------------------
# X-AKSE
# -------------------------------------------------------

scale_x_continuous(
  breaks = seq(2000, 2026, 2),
  limits = c(1999.5, 2027)
) +
  
  # -------------------------------------------------------
# Y-AKSE
# -------------------------------------------------------

scale_y_continuous(
  breaks = seq(-50, 5, 5),
  limits = c(-50, 5)
) +
  
  # -------------------------------------------------------
# TITLER
# -------------------------------------------------------

labs(
  title = "Udviklingen i forbrugernes købelyst",
  
  subtitle = paste0(
    "Kvartalsgennemsnit for F9, 2000 Q1 – 2026 Q3",
    "\nSamlet gennemsnit for hele perioden = -10,8"
  ),
  
  x = "År",
  y = "Nettotal",
  
  caption = paste0(
    "Hvert punkt viser gennemsnittet for ét kvartal.\n",
    "Den røde stiplede linje viser det samlede gennemsnit for hele perioden.\n",
    "Kilde: Danmarks Statistik, FORV1"
  )
) +
  
  # -------------------------------------------------------
# DESIGN
# -------------------------------------------------------

theme_minimal(base_size = 13) +
  
  theme(
    
    plot.title = element_text(
      size = 18,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      lineheight = 1.3,
      margin = margin(b = 20)
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    plot.caption = element_text(
      hjust = 0,
      size = 10,
      lineheight = 1.2,
      margin = margin(t = 15)
    ),
    
    plot.margin = margin(
      20, 30, 20, 20
    )
  )


#graf 2


ggplot(F9_graf, aes(x = periode, y = vaerdi)) +
  
  # Farvet område omkring det historiske gennemsnit
  annotate(
    "rect",
    xmin = 1999.5,
    xmax = 2027,
    ymin = gennemsnit_F9 - 1,
    ymax = gennemsnit_F9 + 1,
    fill = "gold",
    alpha = 0.35
  ) +
  
  # Gennemsnitslinjen
  geom_hline(
    yintercept = gennemsnit_F9,
    color = "darkorange",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  
  # Udviklingen
  geom_line(
    color = "steelblue",
    linewidth = 1.1
  ) +
  
  # Små punkter for kvartaler
  geom_point(
    color = "steelblue",
    size = 1.8
  ) +
  
  # -------------------------------------------------------
# AKSER
# -------------------------------------------------------

scale_x_continuous(
  breaks = seq(2000, 2026, 2),
  limits = c(1999.5, 2027)
) +
  
  scale_y_continuous(
    breaks = seq(-50, 5, 5),
    limits = c(-50, 5)
  ) +
  
  # -------------------------------------------------------
# TITLER
# -------------------------------------------------------

labs(
  title = "Forbrugernes købelyst gennem tiden",
  
  subtitle = paste0(
    "F9 – gennemsnit pr. kvartal, 2000 Q1 – 2026 Q3\n",
    "Historisk gennemsnit: -10,8"
  ),
  
  x = "År",
  y = "Nettotal",
  
  caption = paste0(
    "Jo højere nettotal, desto mere fordelagtigt vurderes det at købe større forbrugsgoder.\n",
    "Det gule område markerer det historiske gennemsnit på ca. -10,8.\n",
    "Kilde: Danmarks Statistik, FORV1"
  )
) +
  
  # -------------------------------------------------------
# DESIGN
# -------------------------------------------------------

theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(
      size = 18,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      lineheight = 1.3,
      margin = margin(b = 18)
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    plot.caption = element_text(
      hjust = 0,
      size = 10,
      lineheight = 1.3,
      margin = margin(t = 15)
    ),
    
    plot.margin = margin(
      20, 30, 20, 20
    )
  )
