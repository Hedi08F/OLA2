library(dkstat)
library(tidyverse)
library(ggplot2)

meta <- dst_meta("NKHC021")

meta

forbrug_raw <- dst_get_data(
  table = "NKHC021",
  FORMAAAL = "*",
  PRISENHED = "*",
  SÆSON = "*",
  Tid = "*"
)


#UNDERSØG DATA

head(forbrug_raw)

names(forbrug_raw)

tail(forbrug_raw)

str(forbrug_raw)


names(forbrug_raw) <- c(
  "Formål",
  "Prisenhed",
  "Sæson",
  "Tid",
  "Værdi"
)

head(forbrug_raw)

names(forbrug_raw)


# UNDERSØG NA-VÆRDIER

# Antal NA i hver kolonne
colSums(is.na(forbrug_raw))

# Antal NA i Værdi
sum(is.na(forbrug_raw$Værdi))

# Vis rækker hvor Værdi er NA
forbrug_raw %>%
  filter(is.na(Værdi))


# UNDERSØG DUBLETTER


# Antal dubletter
sum(duplicated(forbrug_raw))

# Vis eventuelle dubletter
forbrug_raw %>%
  filter(duplicated(forbrug_raw))



#4. RENS DATA


forbrug <- forbrug_raw %>%
  
  # Fjern identiske dubletter
  distinct() %>%
  
  # Fjern rækker hvor Værdi mangler
  filter(!is.na(Værdi))


#LAV ÅR OG KVARTAL

# Tid står fx som 2020K1

forbrug <- forbrug %>%
  mutate(
    aar = as.numeric(substr(Tid, 1, 4)),
    kvartal = as.numeric(substr(Tid, 6, 6))
  )



# FJERN "I ALT"

# "I alt" er den samlede værdi og ikke en selvstændig
# forbrugsgruppe.

forbrug <- forbrug %>%
  filter(Formål != "CPT I alt")


# KONTROLLER DE 15 FORBRUGSGRUPPER


unique(forbrug$Formål)

length(unique(forbrug$Formål))

# KONTROLLER PERIODEN


min(forbrug$aar)

max(forbrug$aar)

head(forbrug)

tail(forbrug)


unique(forbrug$Prisenhed)

unique(forbrug$Sæson)

unique(forbrug$aar)

unique(forbrug$Formål)


#rette kvartal

head(forbrug$Tid, 20)

unique(forbrug$Tid)


forbrug <- forbrug %>%
  mutate(
    
    # År er de første 4 tegn
    aar = as.numeric(substr(Tid, 1, 4)),
    
    # Måned står på plads 6-7
    mdr = as.numeric(substr(Tid, 6, 7)),
    
    # Lav måned om til kvartal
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

unique(forbrug$kvartal)

forbrug %>%
  filter(aar == 2026) %>%
  select(Tid, mdr, kvartal) %>%
  distinct()




# HVAD BRUGTE DANSKERNE FLEST PENGE PÅ I 2022?

forbrug_2022 <- forbrug %>%
  filter(
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret",
    aar == 2022
  )

# Kontroller at hver gruppe har 4 kvartaler
forbrug_2022 %>%
  count(Formål)

# Beregn samlet forbrug i 2022
forbrug_2022_sum <- forbrug_2022 %>%
  group_by(Formål) %>%
  summarise(
    samlet_forbrug = sum(Værdi, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(samlet_forbrug))


# Alle 15 grupper
forbrug_2022_sum

# Gruppen danskerne brugte flest penge på
head(forbrug_2022_sum, 1)




# 2026 – HVAD HAR DANSKERNE BRUGT FLEST PENGE PÅ?
# Faktiske data for Q1 og Q2

forbrug_2026 <- forbrug %>%
  filter(
    aar == 2026,
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret"
  )


nrow(forbrug_2026)


forbrug_2026_sum <- forbrug_2026 %>%
  group_by(Formål) %>%
  summarise(
    samlet_forbrug = sum(Værdi, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(samlet_forbrug))


forbrug_2026_sum


# Gruppen med størst forbrug
head(forbrug_2026_sum, 1)



#graf for 2022 og 2026

# HENT Q1 OG Q2 FOR 2022 OG 2026

graf_data <- forbrug %>%
  filter(
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret",
    aar == 2022 | aar == 2026,
    kvartal == 1 | kvartal == 2
  )



# BEREGN SAMLET FORBRUG FOR Q1 + Q2


graf_data <- graf_data %>%
  group_by(Formål, aar) %>%
  summarise(
    samlet_forbrug = sum(Værdi, na.rm = TRUE),
    .groups = "drop"
  )



# FJERN KODERNE CPA, CPB, CPC OSV. FRA NAVNENE


graf_data <- graf_data %>%
  mutate(
    Formål_navn = substr(Formål, 5, 100),
    aar = as.factor(aar)
  )


ggplot(
  graf_data,
  aes(
    x = reorder(Formål_navn, samlet_forbrug),
    y = samlet_forbrug,
    fill = aar
  )
) +
  
  # Søjler for 2022 og 2026
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  
  # Gør søjlerne vandrette
  coord_flip() +
  
  # Flere intervaller på x-aksen
  scale_y_continuous(
    breaks = seq(0, 175000, by = 25000),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  # Titel, akser og kilde
  labs(
    title = "Boligbenyttelse er fortsat danskernes største forbrugspost",
    subtitle = "Danskernes forbrug i Q1–Q2 2022 sammenlignet med Q1–Q2 2026",
    x = NULL,
    y = "Forbrug (mio. kr.)",
    fill = "År",
    caption = "Kilde: Danmarks Statistik, NKHC021"
  ) +
  
  # Udseende
  theme_minimal(base_size = 12) +
  
  theme(
    
    # Centrer titel
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0.5
    ),
    
    # Centrer undertitel
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    # Titel placeres i forhold til hele grafen
    plot.title.position = "plot",
    
    # Tekst ved forbrugsgrupper
    axis.text.y = element_text(
      size = 10
    ),
    
    # Tal på x-aksen
    axis.text.x = element_text(
      size = 9
    ),
    
    # Titel på x-aksen
    axis.title.x = element_text(
      face = "bold",
      margin = margin(t = 10)
    ),
    
    # Årstal øverst
    legend.position = "top",
    
    # Fjern unødvendige gitterlinjer
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Kilde nederst
    plot.caption = element_text(
      hjust = 0,
      size = 9,
      margin = margin(t = 15)
    ),
    
    # Ekstra plads omkring hele grafen
    plot.margin = margin(
      t = 25,
      r = 60,
      b = 20,
      l = 60
    )
  )






# ANALYSE 2

# HVILKEN FORBRUGSGRUPPE STEG MEST FRA 2020 TIL 2025?


# 1. Vælg 2020 og 2025
forbrug_2020_2025 <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar == 2020 | aar == 2025
  )


# 2. Beregn gennemsnittet af de 4 kvartaler
# Vi lægger IKKE kvartalerne sammen, fordi værdierne er kædede

forbrug_aar <- forbrug_2020_2025 %>%
  group_by(Formål, aar) %>%
  summarise(
    gennemsnit = mean(Værdi, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Formål, aar)


# 3. Beregn procentvis ændring fra 2020 til 2025

vaekst_2020_2025 <- forbrug_aar %>%
  group_by(Formål) %>%
  mutate(
    vaekst_pct = (gennemsnit / lag(gennemsnit) - 1) * 100
  ) %>%
  filter(aar == 2025) %>%
  arrange(desc(vaekst_pct)) %>%
  ungroup()


# 4. Se alle 15 grupper
vaekst_2020_2025


# 5. Se gruppen med størst stigning
head(vaekst_2020_2025, 1)




# GRAF – PROCENTVIS UDVIKLING FRA 2020 TIL 2025


vaekst_graf <- vaekst_2020_2025 %>%
  mutate(
    # Fjern CPA, CPB, CPC osv. fra navnene
    Formål_navn = substr(Formål, 5, 100)
  )

ggplot(
  vaekst_graf,
  aes(
    x = reorder(Formål_navn, vaekst_pct),
    y = vaekst_pct,
    fill = vaekst_pct < 0
  )
) +
  
  # Søjler
  geom_col(
    width = 0.75
  ) +
  
  # Blå ved positiv vækst og rød ved negativ vækst
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "indianred"
    ),
    guide = "none"
  ) +
  
  # Vend grafen
  coord_flip() +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  # Procentakse
  scale_y_continuous(
    breaks = seq(-20, 60, by = 10),
    limits = c(-20, 60),
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  
  labs(
    title = "Restaurant- og hotelforbruget er vokset med over 
  halvdelen fra 2020-2025",
    x = NULL,
    y = "Procentvis ændring",
    caption = "Kilde: Danmarks Statistik, NKHC021"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    # Centreret titel + mere afstand til grafen
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 35)
    ),
    
    plot.title.position = "plot",
    
    # Forbrugsgrupper
    axis.text.y = element_text(
      size = 10
    ),
    
    # Procenttal på aksen
    axis.text.x = element_text(
      size = 10
    ),
    
    # Aksetitel
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 10)
    ),
    
    # Fjern vandrette gitterlinjer
    panel.grid.major.y = element_blank(),
    
    # Kilde
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 15)
    ),
    
    # Behold små margener så grafen stadig er stor
    plot.margin = margin(
      t = 15,
      r = 15,
      b = 15,
      l = 15
    )
  )





#Ekstra analyse forudsige 2026 q3 og q 4 og sammenligne året med 2020


# DATA TIL FORUDSIGELSE


model_data <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar >= 1990
  ) %>%
  filter(!is.na(Værdi)) %>%
  arrange(Formål, aar, kvartal) %>%
  group_by(Formål) %>%
  mutate(
    tid = 1:n()
  )


# Se data
model_data



#FORUDSIG Q3 OG Q4 2026

prognose_2026 <- model_data %>%
  group_by(Formål) %>%
  
  group_modify(~ {
    
    # Lav lineær regression
    model <- lm(
      Værdi ~ tid,
      data = .x
    )
    
    
    # Find sidste tidspunkt
    sidste_tid <- max(.x$tid)
    
    
    # Q3 og Q4 er de næste to tidspunkter
    nye_data <- data.frame(
      tid = c(
        sidste_tid + 1,
        sidste_tid + 2
      )
    )
    
    
    # Forudsig værdierne
    forudsigelse <- predict(
      model,
      newdata = nye_data
    )
    
    
    # Gem Q3 og Q4
    data.frame(
      aar = 2026,
      kvartal = c(3, 4),
      Værdi = round(forudsigelse, 0)
    )
  })


# Se resultatet
prognose_2026


nrow(prognose_2026)


Q3_2026 <- prognose_2026 %>%
  filter(kvartal == 3)

Q3_2026


Q4_2026 <- prognose_2026 %>%
  filter(kvartal == 4)

Q4_2026



# FAKTISKE Q1 OG Q2 2026

faktisk_2026 <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar == 2026,
    kvartal == 1 | kvartal == 2
  ) %>%
  select(
    Formål,
    aar,
    kvartal,
    Værdi
  )


# Se data
faktisk_2026

#HELE 2026


hele_2026 <- bind_rows(
  faktisk_2026,
  prognose_2026
) %>%
  arrange(
    Formål,
    kvartal
  )


# Se hele 2026
hele_2026



# 1. GENNEMSNIT FOR 2020


gennemsnit_2020 <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar == 2020
  ) %>%
  group_by(Formål) %>%
  summarise(
    gennemsnit_2020 = mean(Værdi, na.rm = TRUE)
  )


gennemsnit_2020


#GENNEMSNIT FOR ESTIMERET 2026

# hele_2026 indeholder:
# Q1 = faktisk
# Q2 = faktisk
# Q3 = estimeret
# Q4 = estimeret

gennemsnit_2026 <- hele_2026 %>%
  group_by(Formål) %>%
  summarise(
    gennemsnit_2026 = mean(Værdi, na.rm = TRUE)
  )


gennemsnit_2026



#  SAMMENLIGN 2020 MED ESTIMERET 2026


sammenligning_2020_2026 <- gennemsnit_2020 %>%
  
  left_join(
    gennemsnit_2026,
    by = "Formål"
  ) %>%
  
  mutate(
    vaekst_pct =
      (gennemsnit_2026 / gennemsnit_2020 - 1) * 100
  ) %>%
  
  arrange(
    desc(vaekst_pct)
  )


# Se resultat
sammenligning_2020_2026


# Gruppen med størst stigning
head(sammenligning_2020_2026, 1)



#Graf 2020-2026



graf_2020_2026 <- sammenligning_2020_2026 %>%
  mutate(
    # Fjern CPA, CPB, CPC osv. fra navnene
    Formål_navn = substr(Formål, 5, 100)
  )



ggplot(
  graf_2020_2026,
  aes(
    x = reorder(Formål_navn, vaekst_pct),
    y = vaekst_pct,
    fill = vaekst_pct < 0
  )
) +
  
  # Søjler
  geom_col(
    width = 0.7
  ) +
  
  # Blå = stigning
  # Rød = fald
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "indianred"
    ),
    guide = "none"
  ) +
  
  # Vend grafen
  coord_flip() +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  # Procentakse
  scale_y_continuous(
    breaks = seq(-20, 50, by = 10),
    limits = c(-15, 52),
    labels = function(x) paste0(x, " %")
  ) +
  
  
  labs(
    title = "Restaurant- og hotelforbruget forventes at stige næsten 50 % fra 2020 til 2026",
    subtitle = "Procentvis ændring i realt forbrug fra 2020 til estimeret 2026",
    x = NULL,
    y = "Ændring fra 2020 til 2026",
    caption = "Kilde: Danmarks Statistik, NKHC021"
  ) +
  
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    # Titel
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 10)
    ),
    
    # Undertitel
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 35)
    ),
    
    plot.title.position = "plot",
    
    # Forbrugsgrupper
    axis.text.y = element_text(
      size = 10
    ),
    
    # Procenter
    axis.text.x = element_text(
      size = 10
    ),
    
    # Aksetitel
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 12)
    ),
    
    # Fjern unødvendige linjer
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Kilde
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 20)
    ),
    
    # Plads omkring hele grafen
    plot.margin = margin(
      t = 20,
      r = 30,
      b = 20,
      l = 30
    )
  )




#GENNEMSNIT FOR 2025


gennemsnit_2025 <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar == 2025
  ) %>%
  group_by(Formål) %>%
  summarise(
    gennemsnit_2025 = mean(Værdi, na.rm = TRUE)
  )



# SAMMENLIGN 2025 MED ESTIMERET 2026


sammenligning_2025_2026 <- gennemsnit_2025 %>%
  left_join(
    gennemsnit_2026,
    by = "Formål"
  ) %>%
  mutate(
    vaekst_pct =
      (gennemsnit_2026 / gennemsnit_2025 - 1) * 100
  ) %>%
  arrange(desc(vaekst_pct))


# Se resultatet
sammenligning_2025_2026



#GRAF

graf_2025_2026 <- sammenligning_2025_2026 %>%
  mutate(
    # Fjern CPA, CPB, CPC osv.
    Formål_navn = substr(Formål, 5, 100)
  )



ggplot(
  graf_2025_2026,
  aes(
    x = reorder(Formål_navn, vaekst_pct),
    y = vaekst_pct,
    fill = vaekst_pct < 0
  )
) +
  
  # Søjler
  geom_col(
    width = 0.7
  ) +
  
  # Procenttal ved hver søjle
  geom_text(
    aes(
      label = paste0(round(vaekst_pct, 1), " %")
    ),
    hjust = ifelse(
      graf_2025_2026$vaekst_pct >= 0,
      -0.15,
      1.15
    ),
    size = 3.5
  ) +
  
  # Blå = stigning
  # Rød = fald
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "indianred"
    ),
    guide = "none"
  ) +
  
  # Vend grafen
  coord_flip() +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  # Giv plads til procenttallene
  scale_y_continuous(
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0.12, 0.15))
  ) +
  
  
  labs(
    title = "Forbruget ændrer sig kun moderat fra 2025 til estimeret 2026",
    subtitle = "Forventet procentvis ændring i realt forbrug for de 15 forbrugsgrupper",
    x = NULL,
    y = "Ændring fra 2025 til 2026",
    caption = "Kilde: Danmarks Statistik, NKHC021"
  ) +
  
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    # Titel
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 10)
    ),
    
    # Undertitel
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 35)
    ),
    
    plot.title.position = "plot",
    
    # Navne på forbrugsgrupper
    axis.text.y = element_text(
      size = 10
    ),
    
    # Procentakse
    axis.text.x = element_text(
      size = 10
    ),
    
    # Aksetitel
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 12)
    ),
    
    # Fjern unødvendige gitterlinjer
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Kilde
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 20)
    ),
    
    # Plads omkring grafen
    plot.margin = margin(
      t = 20,
      r = 40,
      b = 20,
      l = 30
    )
  )