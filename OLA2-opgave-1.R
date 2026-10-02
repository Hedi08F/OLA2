#Opgave 1 Boliger og DST

#Opgave 1.1 Det første skridt

library(dkstat)
library(dplyr)

regmeta<-dst_meta("POSTNR1")
regmeta$variables
regmeta$values$PNR20
regmeta$values$KØN
regmeta$values$ALDER
regmeta$values$Tid

my_query<-list(
  PNR20="*",
  KØN="I alt",
  ALDER="Alder i alt",
  Tid="2026"
)
dfBy<-dst_get_data("POSTNR1",query=my_query)

dfBy <- dfBy %>%
  filter(!grepl("Hele landet", PNR20)) %>%
  mutate(
    postnr = sub(" .*", "", PNR20),
    postnr = as.numeric(postnr)
  )

#tabel med de 10 største postområder målt på antal indbyggere

top10_byer <- dfBy %>%
  arrange(desc(value)) %>%
  slice_head(n = 10) %>%
  mutate(
    Område = sub("^\\S+\\s+", "", PNR20),
    Område = sub("\\s*\\(.*\\)$", "", Område)
  ) %>%
  select(Område, value) %>%
  rename(
    `Antal indbyggere` = value
  )

#Opgave 1.2 Kategori-variabel

dfBy <- dfBy %>%
  mutate(
    bycat = case_when(
      value < 1000 ~ "landsby",
      value < 5000 ~ "lille by",
      value < 20000 ~ "almindelig by",
      value < 100000 ~ "større by",
      value >= 100000 ~ "storby"
    )
  )

#tabel der fordeler postområder på bykategori og indbyggertal

bycat_tabel <- dfBy %>%
  mutate(
    Område = sub("^\\S+\\s+", "", PNR20),
    Område = sub("\\s*\\(.*\\)$", "", Område),
    
    Bykategori = factor(
      bycat,
      levels = c(
        "landsby",
        "lille by",
        "almindelig by",
        "større by",
        "storby"
      )
    )
  ) %>%
  group_by(Bykategori) %>%
  arrange(desc(value), .by_group = TRUE) %>%
  slice_head(n = 3) %>%
  ungroup() %>%
  select(Område, value, Bykategori) %>%
  rename(
    Indbyggertal = value
  )

#Opgave 1.3 Merge de to dataframes

bolig <- read.csv("boligsiden.csv")

#vælg de variable fra DST, der skal bruges i merge

dfBy_merge <- dfBy %>%
  select(postnr, bycat)

#sørg for at postnummer har samme datatype

bolig <- bolig %>%
  mutate(
    postnr = as.numeric(postnr)
  )

#merge via postnummer

bolig_merge <- bolig %>%
  left_join(
    dfBy_merge,
    by = "postnr"
  )

View(bolig_merge)

#kontrollér merge

nrow(bolig)
nrow(bolig_merge)
sum(is.na(bolig_merge$bycat))

#Opgave 1.4 Plot

library(ggplot2)

bolig_plot <- bolig_merge %>%
  filter(!is.na(bycat)) %>%
  count(bycat) %>%
  mutate(
    procent = n / sum(n) * 100,
    bycat = factor(
      bycat,
      levels = c(
        "landsby",
        "lille by",
        "almindelig by",
        "større by",
        "storby"
      )
    )
  )

ggplot(bolig_plot, aes(x = bycat, y = procent, fill = bycat)) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(procent, 1), "%")),
    vjust = -0.5
  ) +
  labs(
    title = "Boliger fordelt på bykategori",
    x = "Bykategori",
    y = "Andel af boliger (%)",
    fill = "Bykategori"
  ) +
  theme_minimal()
