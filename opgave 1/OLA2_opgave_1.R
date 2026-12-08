# OLA2 – Opgave 1: Boliger og bystørrelse (DST POSTNR1 + boligsiden.csv)
#
# Spørgsmål: I hvilken slags byer ligger boligerne fra OLA 1?
# Postområder med samme bynavn samles til én by, og byen får en bykategori
# ud fra sit samlede indbyggertal. Kategorien kobles på boligerne via postnummer.

library(dkstat)
library(dplyr)

# INDSTILLINGER 
aar       <- "2026"
boligfil  <- "boligsiden.csv"

# Selvdefinerede grænser med inspiration fra DST's størrelsesintervaller for byer.
# Under 10.000 samles i "landsby" for at holde fem kategorier (analytisk gruppering,
# ikke DST's officielle definition af en landsby)

graenser   <- c(0, 10000, 20000, 50000, 100000, Inf)
kategorier <- c("landsby", "lille by", "almindelig by", "større by", "storby")
hent_ny_data <- FALSE

# Rådata fra API'et gemmes med hentetidspunkt første gang, og derefter genbruges
# den gemte fil. Så ændrer rapportens tal sig ikke, selv om kilden senere reviderer
# sine data. Sæt hent_ny_data til TRUE for bevidst at hente og gemme nye data.

hent_eller_laes <- function(fil, hent) {
  if (!hent_ny_data && file.exists(fil)) return(readRDS(fil))
  d <- hent()
  attr(d, "hentet") <- Sys.time()
  saveRDS(d, fil)
  d
}


# 1.1 HENT INDBYGGERTAL PR. POSTOMRÅDE 

meta <- dst_meta("POSTNR1")
names(meta$values)   # tabellens variable: postnummer, køn, alder og tid

postomr_raa <- hent_eller_laes("raadata_POSTNR1.rds", function()
  dst_get_data("POSTNR1", query = list(PNR20 = "*", KØN = "I alt",
                                       ALDER = "Alder i alt", Tid = aar)))
attr(postomr_raa, "hentet")   # hvornår data er hentet
head(postomr_raa, 1)          # rå række fra DST

postomr <- postomr_raa %>%
  filter(!grepl("Hele landet", PNR20)) %>%
  mutate(
    postnr = as.numeric(sub(" .*", "", PNR20)),
    # PNR20 har formen "1050 1050 København K (Københavns Kommune)":
    # postnummeret står to gange, og kommunen står i parentes
    kommune = sub(".*\\((.*)\\)$", "\\1", PNR20),
    navn   = sub("^([0-9]+ +)+", "", PNR20),       # fjern postnummer (begge gange)
    navn   = sub("\\s*\\(.*\\)$", "", navn),       # fjern kommunen i parentes
    # fjern geografiske endelser, så fx "Aarhus C" og "Aarhus N" bliver "Aarhus"
    by     = sub("\\s+(C|K|M|N|S|V|Ø|NV|NØ|SV|SØ|Øst)$", "", navn)
  )

# Kontrol: hvert postnummer er udfyldt og optræder kun én gang
stopifnot(!anyNA(postomr$postnr), !anyDuplicated(postomr$postnr))

# Saml postområder med samme bynavn til én by
by_samlet <- postomr %>%
  group_by(by) %>%
  summarise(indbyggertal_by = sum(value), antal_postomr = n(),
            antal_kommuner = n_distinct(kommune), .groups = "drop")

# Kontrol: mindst én by skal bestå af flere postområder, ellers er intet samlet
stopifnot(any(by_samlet$antal_postomr > 1))
# Byer, hvis postområder ligger i flere kommuner (bruges i begrænsningerne)
filter(by_samlet, antal_kommuner > 1)

top10_byer <- by_samlet %>% arrange(desc(indbyggertal_by)) %>% slice_head(n = 10)
top10_byer


# 1.2 KATEGORI-VARIABEL 
by_samlet <- by_samlet %>%
  mutate(bycat = cut(indbyggertal_by, breaks = graenser, labels = kategorier,
                     right = FALSE))

# Op til tre eksempler pr. kategori
bycat_eksempler <- by_samlet %>%
  group_by(bycat) %>%
  slice_max(indbyggertal_by, n = 3, with_ties = FALSE) %>%
  ungroup()
bycat_eksempler


# 1.3 MERGE MED BOLIGERNE 
# Bykategorien føres tilbage til hvert postnummer, så den kan kobles på boligerne
postnr_bycat <- postomr %>%
  left_join(select(by_samlet, by, bycat), by = "by") %>%
  select(postnr, by, bycat)

bolig <- read.csv(boligfil)
head(bolig, 1)   # rå række fra OLA 1

bolig <- bolig %>% mutate(postnr = suppressWarnings(as.numeric(postnr)))
# na_matches = "never": boliger uden postnummer må ikke matche noget
bolig_merge <- bolig %>% left_join(postnr_bycat, by = "postnr", na_matches = "never")

# Kontrol: merge må hverken fjerne eller fordoble boliger
stopifnot(nrow(bolig_merge) == nrow(bolig))

kontrol_merge <- data.frame(
  boliger        = nrow(bolig_merge),
  med_bycat      = sum(!is.na(bolig_merge$bycat)),
  uden_bycat     = sum(is.na(bolig_merge$bycat)),
  mangler_postnr = sum(is.na(bolig_merge$postnr))
)
kontrol_merge

# Boliger med et postnummer, der ikke findes i DST (ugyldige værdier)
bolig_merge %>% filter(is.na(bycat), !is.na(postnr)) %>% count(postnr)


# 1.4 FORDELING TIL PLOT 
fordeling <- bolig_merge %>%
  filter(!is.na(bycat)) %>%
  count(bycat, .drop = FALSE) %>%
  mutate(andel = n / sum(n) * 100)
fordeling


# AFPRØVNING OG PERSPEKTIV 

# Afprøvning: samme grænser, men hvert postområde kategoriseres for sig
# (metoden fra den afleverede version). Viser hvor meget bydefinitionen betyder.
fordeling_postomr <- bolig %>%
  left_join(
    postomr %>%
      mutate(bycat_postomr = cut(value, breaks = graenser, labels = kategorier,
                                 right = FALSE)) %>%
      select(postnr, bycat_postomr),
    by = "postnr", na_matches = "never") %>%
  filter(!is.na(bycat_postomr)) %>%
  count(bycat_postomr, .drop = FALSE) %>%
  mutate(andel_postomr = n / sum(n) * 100)

# Perspektiv: hvor bor befolkningen? Hvis boligernes fordeling afviger meget fra
# befolkningens, dækker OLA 1-data ikke Danmark jævnt (boliger til salg er dog
# ikke det samme som indbyggere, så det er en indikation, ikke en test).
befolkning <- by_samlet %>%
  group_by(bycat, .drop = FALSE) %>%
  summarise(indbyggere = sum(indbyggertal_by), .groups = "drop") %>%
  mutate(andel_befolkning = indbyggere / sum(indbyggere) * 100)

sammenligning_1 <- fordeling %>%
  select(bycat, andel_boliger = andel) %>%
  left_join(select(befolkning, bycat, andel_befolkning), by = "bycat") %>%
  left_join(select(fordeling_postomr, bycat = bycat_postomr, andel_postomr),
            by = "bycat")
sammenligning_1

# Tillæg: Sådan fandt vi tabellen
# Opgaven spørger, hvordan man finder en tabel med indbyggertal for byer.
# Mange tabeller hedder blot "Befolkningen 1. januar", så titlen alene
# siger ikke, hvordan befolkningen er opdelt. Vi søger derfor i
# tabellernes variable efter postnumre eller byområder.
alle_tabeller <- dst_get_tables(lang = "da")
alle_tabeller$variabler <- sapply(alle_tabeller$variables, paste, collapse = ", ")

kandidater <- alle_tabeller %>%
  filter(grepl("befolkning", text, ignore.case = TRUE),
         grepl("postnum|byområde", variabler, ignore.case = TRUE)) %>%
  select(id, text, variabler, latestPeriod)

kandidater

# Kontrol: begge tabeller, vi har overvejet, skal være fundet.
stopifnot(all(c("POSTNR1", "BY1") %in% kandidater$id))
