# OLA2 – Opgave 2.1
# Forbrugertillidsindikatorer og forbrugsvækst

# Formålet er: 
# 1) Genskabe DI's forbrugertillidsindikator (DI-FTI) som beskrevet i DI(2016).
# 2) Kontrollere metoden på perioden 2000K1-2016K2.
# 3) Opdatere analysen med de nyeste tilgængelige data.
# 4) Sammenligne DI-FTI og DST-FTI ved hjælp af
# korrelation og forklaringsgrad (R²).
# FORV1 indeholder nu data til og med september 2026,
# så forbrugertilliden kan beregnes for hele 2026K3.
# Den faktiske forbrugsvækst findes nu også for 2026K3 (offentliggjort 20. november 2026).
# Derfor går regressionsanalysen til og med 2026K3.

# 0. Pakker

library(dkstat)
library(dplyr)
library(tidyr)

# 1. Undersøg FORV1
# Hent metadata for tabellen med forbrugerforventninger.

forv_meta <- dst_meta(table = "FORV1",lang = "da")

# Se de tilgængelige indikatorer.
print(forv_meta$values$INDIKATOR)

# 2. Vælg indikatorer

# DI-FTI består ifølge DI (2016) af:
# F2  Familiens økonomiske situation i dag
# F4  Danmarks økonomiske situation i dag
# F9  Større forbrugsgoder – fordelagtigt for øjeblikket
# F10 Større forbrugsgoder – planlagt forbrug de næste 12 mdr.
# F1 er DST's officielle forbrugertillidsindikator.

di_koder <- c("F1","F2","F4","F9","F10")

# Find de fulde tekster, som DST API'et forventer.
valgte <- forv_meta$values$INDIKATOR[forv_meta$values$INDIKATOR$id %in% di_koder,]

print(valgte)

# 3. Hent forbrugertillidsdata fra FORV1

# Hent alle tilgængelige måneder.
# Perioden afgrænses efterfølgende i R.

forv_filter <- list(INDIKATOR = valgte$text,Tid = "*")

forv_raw <- dst_get_data(table = "FORV1",query = forv_filter,lang = "da")

# Kontroller den seneste måned.
print(max(forv_raw$TID))

# 4. Afgræns forbrugertillidsdata

# DI-analysen starter i 2000K1.
# FORV1 indeholder nu juli, august og september 2026,
# så 2026K3 er et komplet kvartal.

forv_periode <- subset(forv_raw,
                       TID >= as.Date("2000-01-01") &
                         TID <= as.Date("2026-09-01"))

# 2000-2025 = 26 hele år = 312 måneder
# Januar-september 2026 = 9 måneder
# I alt = 321 måneder pr. indikator.

print(table(forv_periode$INDIKATOR))

# Kontroller manglende værdier og dubletter.

stopifnot(!anyNA(forv_periode$value),!anyDuplicated(
  forv_periode[, c("INDIKATOR", "TID")] ))

# 5. Omregn månedlige data til kvartaler

# Forbrugertillid er månedlig.
# Forbrugsdata er kvartalsvise.
# Derfor tager vi gennemsnittet af de tre måneder inden for hvert kvartal.

forv_periode$kvartal <- paste0(
  format(forv_periode$TID, "%Y"),
  "K",ceiling(as.integer(format(forv_periode$TID, "%m")) / 3))

# Kontroller at hver indikator har præcis tre måneder i hvert kvartal.

antal_måneder <- with(forv_periode,
                      table(INDIKATOR, kvartal))

stopifnot(all(antal_måneder == 3))

# Beregn kvartalsgennemsnit.

forv_kvartal <- aggregate(
  value ~ INDIKATOR + kvartal,data = forv_periode,FUN = mean)

# 6. Giv indikatorerne korte navne

# Udtræk F-koden fra teksten.

kode <- sub(" .*","",forv_kvartal$INDIKATOR)

navne <- c(
  F1  = "dst_fti",
  F2  = "familie_nu",
  F4  = "danmark_nu",
  F9  = "køb_nu",
  F10 = "køb_fremtid")

forv_kvartal$navn <- unname(navne[kode])

stopifnot(!anyNA(forv_kvartal$navn))

# Fra lang til bred:
# én række pr. kvartal.

tillid <- tidyr::pivot_wider(
  forv_kvartal,
  id_cols = kvartal,
  names_from = navn,
  values_from = value)

# Sorter kronologisk.

tillid <- tillid[order(tillid$kvartal),]

print(tail(tillid))
print(nrow(tillid))

# 7. Beregn DI's forbrugertillidsindikator

# DI-FTI er et simpelt gennemsnit af
# F2, F4, F9 og F10.

di_spørgsmål <- c("familie_nu","danmark_nu","køb_nu","køb_fremtid")

tillid$di_fti <- rowMeans(
  tillid[, di_spørgsmål])

# Kontroller de færdige indikatorer.
# Her skal 2026K3 også kunne ses.
print(tail(tillid[, c("kvartal","di_fti","dst_fti")]))

# 8. Hent forbrugsdata fra NKHC1

# Vi henter to serier:
# 1) Privatforbrug
# Bruges i Opgave 2.1 til at følge DI-analysen.
# 2) Husholdningernes forbrugsudgifter
# Bruges senere i Opgave 2.2 og Opgave 3.
# Vi anvender:
# - 2020-priser, kædede værdier
# - sæsonkorrigerede tal

hent_forbrug <- function(forbrugsart) {filter <- list(
  FORBRUGSART = forbrugsart,
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*")

dst_get_data(table = "NKHC1",query = filter,lang = "da")}

privat_raw <- hent_forbrug("Privatforbrug")

hush_raw <- hent_forbrug(
  "Husholdningernes forbrugsudgifter")

# Kontroller seneste tilgængelige observation.

print(max(privat_raw$TID))
print(max(hush_raw$TID))

# 9. Beregn kvartalsvis årlig realvækst

# Årlig realvækst betyder, at et kvartal sammenlignes
# med samme kvartal året før.
# Eksempel:
# 2000K1 sammenlignes med 1999K1.
# Derfor skal forbrugsdata starte i 1999,
# selv om selve analysen starter i 2000.

beregn_vækst <- function(raw) {periode <- subset(raw,TID >= as.Date("1999-01-01") &
                                                   TID <= as.Date("2026-07-01"))

periode <- periode[order(periode$TID),]

# Kontroller at kvartalerne ligger ubrudt.

kvartalsnummer <- (as.integer(format(periode$TID, "%Y")) * 4L +
                     (as.integer(format(periode$TID, "%m")) - 1L) %/% 3L)
stopifnot(!anyNA(periode$value),all(diff(kvartalsnummer) == 1L))

# Samme kvartal året før.

periode$året_før <- dplyr::lag(periode$value,n = 4)

# Årlig realvækst i procent.

periode$vækst <- (periode$value /periode$året_før - 1) * 100

# Opret kvartalsnavn.

periode$kvartal <- paste0(format(periode$TID, "%Y"),"K",
                          ceiling(as.integer(format(periode$TID, "%m")) / 3))
periode}

privat_periode <- beregn_vækst(privat_raw)

hush_periode <- beregn_vækst(hush_raw)


# 10. Merge forbrugertillid og forbrug

# Kun kvartaler, som findes i begge datasæt, beholdes.
# Derfor vil 1999 automatisk falde ud,
# fordi forbrugertilliden starter i 2000.

saml <- function(tillid, forbrug)
{df <- merge(tillid,forbrug[, c("kvartal","vækst")],
             by = "kvartal",
             sort = TRUE )

stopifnot(
  !anyDuplicated(df$kvartal),
  !anyNA(
    df[, c(
      "vækst",
      "di_fti",
      "dst_fti"
    )]
  )
)

df}


# 11. Definér analyseperioderne

# DI-kontrol:
# 2000K1-2016K2.

kontrol <- subset(
  saml(
    tillid,
    privat_periode
  ),
  kvartal >= "2000K1" &
    kvartal <= "2016K2")

# Opgave 2.1:
# Privatforbrug opdateret til seneste kvartal
# med både tillidsdata og faktisk forbrugsvækst.

data_privat <- saml(
  tillid,
  privat_periode)

# Opgave 2.2 og Opgave 3:
# Husholdningernes forbrugsudgifter.

data_hush <- saml(
  tillid,
  hush_periode)

# Kontroller perioderne.

print(
  range(data_privat$kvartal))

print(
  range(data_hush$kvartal))

print(
  c(
    kontrol = nrow(kontrol),
    privat = nrow(data_privat),
    husholdninger = nrow(data_hush)))

# Forventet:
# kontrol = 66
# data_privat = 107
# data_hush = 107
# Både data_privat og data_hush slutter ved 2026K3.

# 12. Estimér DI- og DST-modellerne

model_di_privat <- lm(
  vækst ~ di_fti,
  data = data_privat
)

model_dst_privat <- lm(
  vækst ~ dst_fti,
  data = data_privat
)

summary(model_di_privat)
summary(model_dst_privat)


# 13. Funktion til korrelation og R²


sammenlign <- function(df, indikator) {
  
  formel <- reformulate(
    termlabels = indikator,
    response = "vækst"
  )
  
  model <- lm(
    formel,
    data = df
  )
  
  c(
    korrelation = cor(
      df[[indikator]],
      df$vækst
    ),
    forklaringsgrad =
      summary(model)$r.squared
  )
}


# 16. Resultattabel – Opgave 2.1

# Funktion til at beregne korrelation og R²
# for én indikator ad gangen.

lav_resultatrække <- function(
    df,
    indikator,
    analyse,
    periode,
    indikatornavn) {
  
  tal <- sammenlign(
    df,
    indikator
  )
  
  data.frame(
    analyse = analyse,
    periode = periode,
    indikator = indikatornavn,
    antal = nrow(df),
    korrelation = unname(
      tal["korrelation"]
    ),
    R2 = unname(
      tal["forklaringsgrad"]
    )
  )
}

# Saml resultaterne

resultat <- rbind(
  
  lav_resultatrække(
    kontrol,
    "di_fti",
    "DI-kontrol",
    "2000K1-2016K2",
    "DI-FTI"
  ),
  
  lav_resultatrække(
    kontrol,
    "dst_fti",
    "DI-kontrol",
    "2000K1-2016K2",
    "DST-FTI"
  ),
  
  lav_resultatrække(
    data_privat,
    "di_fti",
    "Opdateret analyse",
    "2000K1-2026K3",
    "DI-FTI"
  ),
  
  lav_resultatrække(
    data_privat,
    "dst_fti",
    "Opdateret analyse",
    "2000K1-2026K3",
    "DST-FTI"
  )
)

# Afrund kun visningen

resultat_visning <- resultat

resultat_visning$korrelation <- round(
  resultat_visning$korrelation,
  4
)

resultat_visning$R2 <- round(
  resultat_visning$R2,
  4
)

# Vis den færdige tabel

print(
  resultat_visning,
  row.names = FALSE
)

# 17. Kontrol af 2026K3-forbrugertillid

# FORV1 har et komplet 2026K3, og forbrugsvæksten for 2026K3
# er nu også offentliggjort. Derfor indgår 2026K3 i regressionen.

tillid_2026K3 <- subset(
  tillid,
  kvartal == "2026K3")

print(tillid_2026K3[, c(
  "kvartal",
  "di_fti",
  "dst_fti")])