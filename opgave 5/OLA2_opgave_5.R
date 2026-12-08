# OLA2 – Opgave 5: Husholdningernes forbrug i ni europæiske lande (Eurostat API)
#
# Alle delopgaver bruger samme vækstdefinition: kvartalsvis årlig realvækst,
# dvs. et kvartal sammenlignet med samme kvartal året før (lag 4).
# Derfor bruges ikke-sæsonkorrigerede data (NSA): sæsonen er den samme i begge kvartaler.

library(eurostat)
library(dplyr)
library(tidyr)

# INDSTILLINGER 
lande <- c(DK = "Danmark", BE = "Belgien", NL = "Nederlandene", SE = "Sverige",
           AT = "Østrig", DE = "Tyskland", FR = "Frankrig", IT = "Italien",
           ES = "Spanien")
start_kvartal <- "2000-Q1"
slut_kvartal  <- "2026-Q3"                  # fast slutpunkt, så tallene ikke ændrer sig ved ny kørsel
corona_5_3    <- c("2020-Q1", "2021-Q4")    # fjernes som outlier i 5.3
corona_5_4    <- c("2020-Q1", "2023-Q2")    # perioden fra opgaveteksten i 5.4
foer_corona   <- c("2000-Q1", "2019-Q4")    # sammenligningsgrundlag i 5.4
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


# 5.1 HENT DATA OG BEREGN ÅRLIG REALVÆKST 
raa <- hent_eller_laes("raadata_namq_10_gdp.rds", function()
  get_eurostat("namq_10_gdp", time_format = "raw",
               filters = list(geo = names(lande), na_item = "P31_S14_S15",
                              unit = "CLV20_MEUR", s_adj = "NSA", freq = "Q")))
attr(raa, "hentet")   # hvornår data er hentet
if ("time" %in% names(raa)) raa <- rename(raa, TIME_PERIOD = time)
# Eurostat kan levere geo og TIME_PERIOD som faktorer. Vi gør dem til tekst,
# så vi kan finde max() og sammenligne kvartaler som "2020-Q1".
raa$geo <- as.character(raa$geo)
raa$TIME_PERIOD <- as.character(raa$TIME_PERIOD)
head(raa, 1)          # rå række fra Eurostat

# Kontrol: seneste kvartal med data for hvert land.
# slut_kvartal skal være det seneste kvartal, som alle ni lande har.
seneste_pr_land <- raa %>%
  filter(!is.na(values)) %>%
  group_by(geo) %>%
  summarise(sidste = max(TIME_PERIOD))
seneste_pr_land
min(seneste_pr_land$sidste)     # seneste fælles kvartal
if (slut_kvartal != min(seneste_pr_land$sidste)) {
  warning("slut_kvartal er ikke det seneste fælles kvartal – ret slut_kvartal øverst")
}

# Kontrol: én observation pr. land og kvartal
stopifnot(!anyDuplicated(raa[c("geo", "TIME_PERIOD")]))

# Kontrol: alle forventede kvartaler findes for alle lande, også 1999, som lag(4) bruger.
# Listen bygges uafhængigt af de hentede data.
forventede <- paste0(rep(1999:2026, each = 4), "-Q", 1:4)
forventede <- forventede[forventede <= slut_kvartal]
mangler <- expand.grid(geo = names(lande), TIME_PERIOD = forventede,
                       stringsAsFactors = FALSE) %>%
  anti_join(filter(raa, !is.na(values)), by = c("geo", "TIME_PERIOD"))
mangler                      # skal være tom
stopifnot(nrow(mangler) == 0)

vaekst <- raa %>%
  select(geo, TIME_PERIOD, values) %>%
  arrange(geo, TIME_PERIOD) %>%
  group_by(geo) %>%
  mutate(vaekst = (values / lag(values, 4) - 1) * 100) %>%   # 1999 bruges kun som grundlag
  ungroup() %>%
  filter(TIME_PERIOD >= start_kvartal, TIME_PERIOD <= slut_kvartal) %>%
  mutate(land = unname(lande[geo]))

# Kontrol: alle lande har samme antal kvartaler, når slutkvartalet og har ingen huller
kontrol_5_1 <- vaekst %>%
  group_by(land) %>%
  summarise(foerste = min(TIME_PERIOD), sidste = max(TIME_PERIOD),
            kvartaler = n(), mangler = sum(is.na(vaekst)), .groups = "drop")
kontrol_5_1
# Sanity check: 9 lande × 107 kvartaler (2000-Q1 til 2026-Q3) = 963 rækker
stopifnot(nrow(vaekst) == length(lande) * sum(forventede >= start_kvartal))
stopifnot(all(kontrol_5_1$sidste == slut_kvartal),
          length(unique(kontrol_5_1$kvartaler)) == 1,
          all(kontrol_5_1$mangler == 0))


# 5.2 HØJESTE GENNEMSNITLIGE VÆKST 
gns_5_2 <- vaekst %>%
  group_by(land) %>%
  summarise(gns = mean(vaekst), sd = sd(vaekst), .groups = "drop") %>%
  arrange(desc(gns))
gns_5_2


# 5.3 CORONA SOM OUTLIER 
gns_5_3 <- vaekst %>%
  filter(!(TIME_PERIOD >= corona_5_3[1] & TIME_PERIOD <= corona_5_3[2])) %>%
  group_by(land) %>%
  summarise(gns_uden = mean(vaekst), .groups = "drop") %>%
  left_join(select(gns_5_2, land, gns_med = gns), by = "land") %>%
  mutate(forskel = gns_uden - gns_med) %>%
  arrange(desc(abs(forskel)))
gns_5_3


# 5.4 HVOR FALDT VÆKSTEN MEST? 
# Fald = gennemsnit i corona-perioden minus gennemsnit før corona
gns_periode <- function(fra, til) {
  vaekst %>%
    filter(TIME_PERIOD >= fra, TIME_PERIOD <= til) %>%
    group_by(land) %>%
    summarise(gns = mean(vaekst), .groups = "drop")
}

fald_5_4 <- gns_periode(foer_corona[1], foer_corona[2]) %>%
  rename(gns_foer = gns) %>%
  left_join(rename(gns_periode(corona_5_4[1], corona_5_4[2]), gns_corona = gns), by = "land") %>%
  mutate(fald = gns_corona - gns_foer) %>%
  arrange(fald)
fald_5_4

gns_fald_alle <- mean(fald_5_4$fald)   # reference: gennemsnit for de ni lande
gns_fald_alle

# Afprøvning af valget: ændrer rækkefølgen sig med en kortere førperiode (2015-2019)?
# 2000-2019 indeholder finanskrisen, så vi tester om den påvirker resultatet.
foer_kort <- c("2015-Q1", "2019-Q4")
fald_kort <- gns_periode(foer_kort[1], foer_kort[2]) %>%
  rename(gns_foer_kort = gns) %>%
  left_join(select(fald_5_4, land, gns_corona, fald), by = "land") %>%
  mutate(fald_kort = gns_corona - gns_foer_kort,
         rang_lang = rank(fald), rang_kort = rank(fald_kort)) %>%
  arrange(rang_lang)
fald_kort