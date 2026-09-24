# ============================================================
# OLA2 - Opgave 2.1
# Forbrugertillidsindikatorer og forbrugsvækst
# ============================================================

# Formål:
# 1) Genskabe DI's forbrugertillidsindikator (DI-FTI)
#    som beskrevet i Baum (2016).
# 2) Kontrollere metoden på perioden 2000K1-2016K2.
# 3) Opdatere analysen frem til 2026K2.
# 4) Sammenligne DI-FTI med DST-FTI ved hjælp af
#    korrelation og R².
#
# Datakilder:
# FORV1 - Forbrugerforventninger
# NKHC1 - Nationalregnskabets forbrugsdata


# ============================================================
# 0. Pakker
# ============================================================

library(dkstat)


# ============================================================
# 1. Undersøg tabellen med forbrugerforventninger
# ============================================================

# dst_meta henter beskrivelsen af tabellen uden at hente data.
# Vi bruger metadata til at se de præcise indikatorer,
# som findes i FORV1.

forv_meta <- dst_meta(
  table = "FORV1",
  lang = "da"
)

# Se alle spørgsmål/indikatorer i undersøgelsen.
print(forv_meta$values$INDIKATOR)


# ============================================================
# 2. Vælg de indikatorer, vi skal bruge
# ============================================================

# DI-FTI består ifølge Baum (2016) af fire spørgsmål:
#
# F2  Familiens økonomiske situation i dag
# F4  Danmarks økonomiske situation i dag
# F9  Større forbrugsgoder - fordelagtigt for øjeblikket
# F10 Større forbrugsgoder - planlagt forbrug de næste 12 mdr.
#
# F1 er DST's officielle forbrugertillidsindikator.
#
# DST-FTI bygger bl.a. på F2, F3, F4, F5 og F9.
# DI bruger F2, F4, F9 og F10.

di_koder <- c(
  "F1",
  "F2",
  "F4",
  "F9",
  "F10"
)

# Find de fulde indikatortekster, som API'et forventer.
valgte <- forv_meta$values$INDIKATOR[
  forv_meta$values$INDIKATOR$id %in% di_koder,
]

print(valgte)


# ============================================================
# 3. Hent forbrugerforventninger fra FORV1
# ============================================================

# "*" betyder, at alle tilgængelige måneder hentes.
# Perioden afgrænses bagefter i R.

forv_filter <- list(
  INDIKATOR = valgte$text,
  Tid = "*"
)

forv_raw <- dst_get_data(
  table = "FORV1",
  query = forv_filter,
  lang = "da"
)

# Kontrol: seneste måned i data.
print(max(forv_raw$TID))


# ============================================================
# 4. Afgræns tillidsdata
# ============================================================

# Start:
# Januar 2000, fordi Baum-analysen starter i 2000K1.
#
# Slut:
# Juni 2026, så 2026K2 er det sidste komplette kvartal.
# Juli og august 2026 ville kun give et ufuldstændigt 2026K3.

forv_periode <- subset(
  forv_raw,
  TID >= as.Date("2000-01-01") &
    TID <= as.Date("2026-06-01")
)

# 2000-2025 = 26 hele år = 312 måneder
# plus januar-juni 2026 = 6 måneder
# i alt 318 måneder pr. indikator.

print(table(forv_periode$INDIKATOR))

# Kontroller at der ikke er manglende værdier eller dubletter.
stopifnot(
  !anyNA(forv_periode$value),
  !anyDuplicated(
    forv_periode[, c("INDIKATOR", "TID")]
  )
)


# ============================================================
# 5. Omregn månedlige tillidsdata til kvartaler
# ============================================================

# Forbrugertilliden er månedlig, mens forbrugsdata er
# kvartalsvise.
#
# Derfor omregner vi månederne til kvartaler og tager
# gennemsnittet af de tre måneder i hvert kvartal.

forv_periode$kvartal <- paste0(
  format(forv_periode$TID, "%Y"),
  "K",
  ceiling(
    as.integer(format(forv_periode$TID, "%m")) / 3
  )
)

# Kontroller at hvert kvartal indeholder præcis tre måneder
# for hver indikator.

antal_måneder <- with(
  forv_periode,
  table(INDIKATOR, kvartal)
)

stopifnot(
  all(antal_måneder == 3)
)

# Beregn kvartalsgennemsnittet.
forv_kvartal <- aggregate(
  value ~ INDIKATOR + kvartal,
  data = forv_periode,
  FUN = mean
)


# ============================================================
# 6. Giv indikatorerne korte navne
# ============================================================

# Indikatorteksten starter fx med "F2 ...".
# Vi udtrækker først selve koden.

kode <- sub(
  " .*",
  "",
  forv_kvartal$INDIKATOR
)

# Giv koderne korte og forståelige variabelnavne.
navne <- c(
  F1  = "dst_fti",
  F2  = "familie_nu",
  F4  = "danmark_nu",
  F9  = "køb_nu",
  F10 = "køb_fremtid"
)

forv_kvartal$navn <- unname(
  navne[kode]
)

# Hvis en kode ikke er blevet matchet korrekt,
# bliver navnet NA. Så stopper analysen.
stopifnot(
  !anyNA(forv_kvartal$navn)
)

# Omform data fra lang til bred:
# én række pr. kvartal og én kolonne pr. indikator.

tillid <- tidyr::pivot_wider(
  forv_kvartal,
  id_cols = kvartal,
  names_from = navn,
  values_from = value
)

# Sorter kvartalerne kronologisk.
tillid <- tillid[
  order(tillid$kvartal),
]

print(head(tillid))
print(nrow(tillid))


# ============================================================
# 7. Byg DI's forbrugertillidsindikator
# ============================================================

# Baum (2016) beskriver DI-FTI som et simpelt gennemsnit
# af fire spørgsmål.
#
# Der bruges ingen vægte:
# alle fire spørgsmål tæller lige meget.

di_spørgsmål <- c(
  "familie_nu",
  "danmark_nu",
  "køb_nu",
  "køb_fremtid"
)

tillid$di_fti <- rowMeans(
  tillid[, di_spørgsmål]
)

# Kontroller de færdige DI- og DST-indikatorer.
print(
  head(
    tillid[, c(
      "kvartal",
      "di_fti",
      "dst_fti"
    )]
  )
)


# ============================================================
# 8. Hent forbrugsdata fra NKHC1
# ============================================================

# Vi henter to serier:
#
# 1) Privatforbrug
#    Bruges til at genskabe og opdatere Baum-analysen.
#
# 2) Husholdningernes forbrugsudgifter
#    Gemmes til Opgave 2.2 og Opgave 3.
#
# Vi bruger:
#
# 2020-priser, kædede værdier:
# Prisudviklingen er fjernet, så vi analyserer realt forbrug.
#
# Sæsonkorrigeret:
# Faste sæsonmønstre, fx julehandel, er korrigeret.

hent_forbrug <- function(forbrugsart) {
  
  filter <- list(
    FORBRUGSART = forbrugsart,
    PRISENHED = "2020-priser, kædede værdier",
    SÆSON = "Sæsonkorrigeret",
    Tid = "*"
  )
  
  dst_get_data(
    table = "NKHC1",
    query = filter,
    lang = "da"
  )
}

privat_raw <- hent_forbrug(
  "Privatforbrug"
)

hush_raw <- hent_forbrug(
  "Husholdningernes forbrugsudgifter"
)

# Kontroller seneste observation.
print(max(privat_raw$TID))
print(max(hush_raw$TID))


# ============================================================
# 9. Beregn kvartalsvis årlig realvækst
# ============================================================

# Årlig vækst betyder, at hvert kvartal sammenlignes
# med samme kvartal året før.
#
# Eksempel:
# 2023K2 sammenlignes med 2022K2.
#
# Derfor bruger vi lag på fire kvartaler.

beregn_vækst <- function(raw) {
  
  # 1999 hentes kun for at kunne beregne væksten i 2000.
  periode <- subset(
    raw,
    TID >= as.Date("1999-01-01") &
      TID <= as.Date("2026-04-01")
  )
  
  periode <- periode[
    order(periode$TID),
  ]
  
  # Kontroller at kvartalerne ligger ubrudt.
  kvartalsnummer <- (
    as.integer(format(periode$TID, "%Y")) * 4L +
      (
        as.integer(format(periode$TID, "%m")) - 1L
      ) %/% 3L
  )
  
  stopifnot(
    !anyNA(periode$value),
    all(diff(kvartalsnummer) == 1L)
  )
  
  # Samme kvartal året før.
  periode$året_før <- dplyr::lag(
    periode$value,
    n = 4
  )
  
  # Årlig realvækst i procent.
  periode$vækst <- (
    periode$value /
      periode$året_før - 1
  ) * 100
  
  # Opret kvartalsnavn, fx 2023K2.
  periode$kvartal <- paste0(
    format(periode$TID, "%Y"),
    "K",
    ceiling(
      as.integer(format(periode$TID, "%m")) / 3
    )
  )
  
  periode
}

privat_periode <- beregn_vækst(
  privat_raw
)

hush_periode <- beregn_vækst(
  hush_raw
)

# De første fire rækker er NA,
# fordi 1998 ikke er hentet.
print(
  head(
    privat_periode[
      , c("kvartal", "value", "vækst")
    ],
    8
  )
)


# ============================================================
# 10. Merge tillidsdata og forbrugsdata
# ============================================================

# merge beholder kun kvartaler, som findes i begge datasæt.
#
# Kvartalerne fra 1999 falder derfor automatisk ud,
# fordi tillidsdata først starter i 2000.

saml <- function(tillid, forbrug) {
  
  df <- merge(
    tillid,
    forbrug[, c(
      "kvartal",
      "vækst"
    )],
    by = "kvartal",
    sort = TRUE
  )
  
  # Datakontrol.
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
  
  df
}


# ============================================================
# 11. Definér analyseperioderne
# ============================================================

# 1) Artikelkontrol:
# Samme periode som Baum (2016).

kontrol <- subset(
  saml(
    tillid,
    privat_periode
  ),
  kvartal >= "2000K1" &
    kvartal <= "2016K2"
)

# 2) Hovedanalyse i Opgave 2.1:
# Samme forbrugsserie som Baum,
# men opdateret frem til 2026K2.

data_privat <- saml(
  tillid,
  privat_periode
)

# 3) Gem husholdningernes forbrugsudgifter
# til Opgave 2.2 og Opgave 3.

data_hush <- saml(
  tillid,
  hush_periode
)

# Kontroller antallet af kvartaler.
stopifnot(
  nrow(kontrol) == 66,
  nrow(data_privat) == 106,
  nrow(data_hush) == 106
)

print(
  c(
    kontrol = nrow(kontrol),
    privat = nrow(data_privat),
    husholdninger = nrow(data_hush)
  )
)


# ============================================================
# 12. Estimér DI- og DST-modellerne
# ============================================================

# Begge modeller er simple lineære regressioner:
#
# vækst = b0 + b1 * indikator + fejl
#
# DI-FTI består godt nok af fire spørgsmål,
# men spørgsmålene er først samlet til én indikator.
# Derfor har regressionen kun én forklarende variabel.

model_di_privat <- lm(
  vækst ~ di_fti,
  data = data_privat
)

model_dst_privat <- lm(
  vækst ~ dst_fti,
  data = data_privat
)

# Funktion til at beregne korrelation og R².
#
# I en simpel lineær regression med konstantled gælder:
# R² = korrelation²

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


# ============================================================
# 13. Figur 1 - kontrol mod Baum (2016)
# ============================================================

# DI-FTI og årlig realvækst i privatforbruget
# 2000K1-2016K2

x <- seq_len(
  nrow(kontrol)
)

# Gem normale grafikindstillinger.
gamle_indstillinger <- par(
  no.readonly = TRUE
)

# Ekstra plads til højre y-akse.
par(
  mar = c(5, 4.5, 4, 4.5)
)

# ------------------------------------------------------------
# Forbrugsvækst - søjler
# ------------------------------------------------------------

plot(
  x,
  kontrol$vækst,
  type = "n",
  ylim = c(-8, 8),
  xlim = c(
    0.5,
    nrow(kontrol) + 0.5
  ),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

rect(
  xleft = x - 0.32,
  ybottom = 0,
  xright = x + 0.32,
  ytop = kontrol$vækst,
  col = "deepskyblue3",
  border = NA
)

# Højre y-akse: procent.
axis(
  side = 4,
  at = c(
    -8, -5, -3, 0, 3, 5, 8
  )
)

mtext(
  "Pct.",
  side = 4,
  line = 2.5
)

# ------------------------------------------------------------
# DI-FTI - linje
# ------------------------------------------------------------

par(
  new = TRUE
)

plot(
  x,
  kontrol$di_fti,
  type = "l",
  lwd = 2,
  col = "grey40",
  ylim = c(-25, 25),
  xlim = c(
    0.5,
    nrow(kontrol) + 0.5
  ),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

# Venstre y-akse: nettotal.
axis(
  side = 2,
  at = c(
    -25, -17, -8, 0, 8, 17, 25
  )
)

mtext(
  "Nettotal",
  side = 2,
  line = 2.5
)

# Nul-linje.
abline(
  h = 0,
  col = "grey75",
  lwd = 1
)

# ------------------------------------------------------------
# X-akse
# ------------------------------------------------------------

år <- 2000:2016

år_position <- match(
  paste0(
    år,
    "K1"
  ),
  kontrol$kvartal
)

gyldig <- !is.na(
  år_position
)

axis(
  side = 1,
  at = år_position[gyldig],
  labels = sprintf(
    "%02d",
    år[gyldig] %% 100
  ),
  cex.axis = 0.8
)

# ------------------------------------------------------------
# Titel og forklaring
# ------------------------------------------------------------

title(
  main =
    "DI's forbrugertillidsindikator følger i højere grad privatforbruget",
  cex.main = 0.95
)

mtext(
  "DI's forbrugertillidsindikator er et simpelt gennemsnit af 4 ud af 12 spørgsmål",
  side = 3,
  line = 0.4,
  adj = 0,
  cex = 0.7
)

legend(
  "bottomleft",
  inset = c(0, -0.25),
  legend = c(
    "DI's forbrugertillidsindikator",
    "Årlig realvækst i privatforbruget (højre akse)"
  ),
  col = c(
    "grey40",
    "deepskyblue3"
  ),
  lty = c(
    1,
    NA
  ),
  lwd = c(
    2,
    NA
  ),
  pch = c(
    NA,
    15
  ),
  pt.cex = 1.3,
  bty = "n",
  xpd = TRUE,
  cex = 0.75
)

# Gendan grafikindstillinger.
par(
  gamle_indstillinger
)


# ============================================================
# 14. Figur 2 - opdateret analyse til 2026K2
# ============================================================

x_privat <- seq_len(
  nrow(data_privat)
)

gamle_indstillinger <- par(
  no.readonly = TRUE
)

par(
  mar = c(5, 4.5, 4, 4.5)
)

# ------------------------------------------------------------
# Forbrugsvækst - søjler
# ------------------------------------------------------------

plot(
  x_privat,
  data_privat$vækst,
  type = "n",
  ylim = c(-10, 10),
  xlim = c(
    0.5,
    nrow(data_privat) + 0.5
  ),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

rect(
  xleft = x_privat - 0.32,
  ybottom = 0,
  xright = x_privat + 0.32,
  ytop = data_privat$vækst,
  col = "deepskyblue3",
  border = NA
)

axis(
  side = 4,
  at = c(
    -10, -5, 0, 5, 10
  )
)

mtext(
  "Pct.",
  side = 4,
  line = 2.5
)

# ------------------------------------------------------------
# DI-FTI - linje
# ------------------------------------------------------------

par(
  new = TRUE
)

plot(
  x_privat,
  data_privat$di_fti,
  type = "l",
  lwd = 2,
  col = "grey40",
  ylim = c(-40, 25),
  xlim = c(
    0.5,
    nrow(data_privat) + 0.5
  ),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

axis(
  side = 2,
  at = c(
    -40, -30, -20, -10, 0, 10, 20
  )
)

mtext(
  "Nettotal",
  side = 2,
  line = 2.5
)

abline(
  h = 0,
  col = "grey75",
  lwd = 1
)

# ------------------------------------------------------------
# X-akse
# ------------------------------------------------------------

år_opdateret <- 2000:2026

år_position_opdateret <- match(
  paste0(
    år_opdateret,
    "K1"
  ),
  data_privat$kvartal
)

gyldig_opdateret <- !is.na(
  år_position_opdateret
)

axis(
  side = 1,
  at =
    år_position_opdateret[
      gyldig_opdateret
    ],
  labels = sprintf(
    "%02d",
    år_opdateret[
      gyldig_opdateret
    ] %% 100
  ),
  las = 2,
  cex.axis = 0.7
)

# ------------------------------------------------------------
# Titel og forklaring
# ------------------------------------------------------------

title(
  main =
    "DI-FTI og årlig realvækst i privatforbruget, 2000K1-2026K2",
  cex.main = 0.95
)

mtext(
  "Opdatering af analysen fra Baum (2016)",
  side = 3,
  line = 0.4,
  adj = 0,
  cex = 0.7
)

legend(
  "bottomleft",
  inset = c(0, -0.25),
  legend = c(
    "DI's forbrugertillidsindikator",
    "Årlig realvækst i privatforbruget (højre akse)"
  ),
  col = c(
    "grey40",
    "deepskyblue3"
  ),
  lty = c(
    1,
    NA
  ),
  lwd = c(
    2,
    NA
  ),
  pch = c(
    NA,
    15
  ),
  pt.cex = 1.3,
  bty = "n",
  xpd = TRUE,
  cex = 0.75
)

par(
  gamle_indstillinger
)


# ============================================================
# 15. Resultattabel - Opgave 2.1
# ============================================================

# Funktionen laver én række til resultattabellen.
# Tallene beregnes direkte fra data, så tabellen automatisk
# ændres, hvis analyseperioden ændres.

lav_resultatrække <- function(
    df,
    indikator,
    analyse,
    periode,
    indikatornavn
) {
  
  tal <- sammenlign(
    df,
    indikator
  )
  
  data.frame(
    analyse = analyse,
    periode = periode,
    indikator = indikatornavn,
    antal = nrow(df),
    korrelation =
      unname(
        tal["korrelation"]
      ),
    R2 =
      unname(
        tal["forklaringsgrad"]
      )
  )
}

resultat <- rbind(
  
  lav_resultatrække(
    kontrol,
    "di_fti",
    "Artikelkontrol",
    "2000K1-2016K2",
    "DI-FTI"
  ),
  
  lav_resultatrække(
    kontrol,
    "dst_fti",
    "Artikelkontrol",
    "2000K1-2016K2",
    "DST-FTI"
  ),
  
  lav_resultatrække(
    data_privat,
    "di_fti",
    "Opdateret analyse",
    "2000K1-2026K2",
    "DI-FTI"
  ),
  
  lav_resultatrække(
    data_privat,
    "dst_fti",
    "Opdateret analyse",
    "2000K1-2026K2",
    "DST-FTI"
  )
)

# Afrund kun visningen.
resultat_visning <- resultat

resultat_visning$korrelation <- round(
  resultat_visning$korrelation,
  4
)

resultat_visning$R2 <- round(
  resultat_visning$R2,
  4
)

print(
  resultat_visning,
  row.names = FALSE
)


# ============================================================
# 16. Følsomhedsanalyse - dokumentation
# ============================================================

# Vores kontrolresultat rammer ikke præcis de værdier,
# som Baum (2016) rapporterer.
#
# Baum:
# DI-FTI ca. r = 0,73 og R² = 0,54.
#
# Vi har derfor undersøgt flere mulige metodiske valg
# for perioden 2000K1-2016K2.
#
# Resultater:
#
# Privatforbrug, sæsonkorrigeret
# r = 0,6701
# R² = 0,4491
#
# Husholdningernes forbrugsudgifter
# r = 0,6667
# R² = 0,4445
#
# Privatforbrug, ikke sæsonkorrigeret
# r = 0,6640
# R² = 0,4409
#
# Sidste måned i kvartalet i stedet for kvartalsgennemsnit
# r = 0,6493
# R² = 0,4216
#
# Slutpunkt 2015K4 i stedet for 2016K2
# r = 0,6700
# R² = 0,4489
#
# Ingen af disse valg genskaber artiklens præcise tal.
#
# Vi genskaber dog samme overordnede resultat:
# DI-FTI har en stærkere sammenhæng med forbrugsvæksten
# end DST-FTI.
#
# Forskellen kan blandt andet hænge sammen med senere
# revisioner af nationalregnskabet eller metodedetaljer,
# som ikke fremgår fuldstændigt af artiklen.






# ============================================================
# Opgave 2.2 - Forudsigelse af forbruget i 2026K3
# ============================================================

# Formål:
# At forudsige den årlige realvækst i husholdningernes
# forbrugsudgifter i 2026K3 ved hjælp af DI-FTI og DST-FTI.
#
# Modellerne estimeres på historiske data til og med 2026K2.
#
# FORV1 indeholder nu juli, august og september 2026.
# Derfor kan vi beregne et komplet FTI for 2026K3.
#
# 2026K3 bruges kun til prediction og indgår ikke
# i estimationen af modellerne.


# ============================================================
# 1. Estimér modellerne på data til og med 2026K2
# ============================================================

# Y = årlig realvækst i husholdningernes forbrugsudgifter
#
# X = henholdsvis DI-FTI og DST-FTI

model_di_22 <- lm(
  vækst ~ di_fti,
  data = data_hush
)

model_dst_22 <- lm(
  vækst ~ dst_fti,
  data = data_hush
)

summary(model_di_22)
summary(model_dst_22)

forv_check <- dst_get_data(
  table = "FORV1",
  query = forv_filter,
  lang = "da"
)

max(forv_check$TID)
# ------------------------------------------------------------
# Fortolkning af DST-modellen
# ------------------------------------------------------------

# Intercept = 1,407
# Hvis DST-FTI er 0, estimerer modellen en årlig realvækst
# på ca. 1,41 pct.
#
# Koefficienten for DST-FTI = 0,159.
# Når DST-FTI stiger med 1 point, er det forbundet med
# ca. 0,159 procentpoint højere årlig realvækst.
#
# P-værdien er meget mindre end 0,05.
# Sammenhængen er derfor statistisk signifikant.
#
# R² = 0,2714.
# Modellen forklarer ca. 27,1 % af variationen i væksten.
#
# Residual standard error = 2,356.
# Modellens fejl ligger typisk omkring 2,36 procentpoint.


# ------------------------------------------------------------
# Fortolkning af DI-modellen
# ------------------------------------------------------------

# Intercept = 2,230.
#
# Koefficienten for DI-FTI = 0,188.
# Når DI-FTI stiger med 1 point, er det forbundet med
# ca. 0,188 procentpoint højere årlig realvækst.
#
# P-værdien er meget mindre end 0,05.
# Sammenhængen er derfor statistisk signifikant.
#
# R² = 0,3843.
# Modellen forklarer ca. 38,4 % af variationen i væksten.
#
# Residual standard error = 2,166.
#
# DI-modellen har højere R² og lavere residual standard error
# end DST-modellen i det historiske datasæt.


# ============================================================
# 2. Udvælg juli, august og september 2026
# ============================================================

forv_2026K3 <- subset(
  forv_raw,
  TID >= as.Date("2026-07-01") &
    TID <= as.Date("2026-09-01")
)

# Kontroller at alle tre måneder er med.
table(forv_2026K3$TID)


# ============================================================
# 3. Find indikator-koderne F1, F2, F4, F9 og F10
# ============================================================

# Hent F-koden fra variablen INDIKATOR.
forv_2026K3$kode <- sub(
  " .*",
  "",
  forv_2026K3$INDIKATOR
)

# Behold kun de fem indikatorer, vi skal bruge.
forv_2026K3 <- subset(
  forv_2026K3,
  kode %in% c("F1", "F2", "F4", "F9", "F10")
)


# ============================================================
# 4. Giv indikatorerne korte navne
# ============================================================

navne <- c(
  F1  = "dst_fti",
  F2  = "familie_nu",
  F4  = "danmark_nu",
  F9  = "køb_nu",
  F10 = "køb_fremtid"
)

forv_2026K3$navn <- navne[forv_2026K3$kode]

# Kontroller data.
forv_2026K3[, c(
  "INDIKATOR",
  "TID",
  "value",
  "kode",
  "navn"
)]


# ============================================================
# 5. Beregn kvartalsgennemsnittet for hver indikator
# ============================================================

fti_2026K3 <- aggregate(
  value ~ navn,
  data = forv_2026K3,
  FUN = mean
)

fti_2026K3


# ============================================================
# 6. Beregn DI-FTI og DST-FTI for 2026K3
# ============================================================

# DI bruger F2, F4, F9 og F10.
di_spørgsmål <- c(
  "familie_nu",
  "danmark_nu",
  "køb_nu",
  "køb_fremtid"
)

# DI-FTI = gennemsnittet af F2, F4, F9 og F10.
di_fti_2026K3 <- mean(
  fti_2026K3$value[
    fti_2026K3$navn %in% di_spørgsmål
  ]
)

# DST-FTI = F1.
dst_fti_2026K3 <- fti_2026K3$value[
  fti_2026K3$navn == "dst_fti"
]

print(di_fti_2026K3)
print(dst_fti_2026K3)


# ============================================================
# 7. Forudsig væksten i 2026K3
# ============================================================

# Prediction med DI-modellen.
prediction_di_2026K3 <- predict(
  model_di_22,
  newdata = data.frame(
    di_fti = di_fti_2026K3
  )
)

# Prediction med DST-modellen.
prediction_dst_2026K3 <- predict(
  model_dst_22,
  newdata = data.frame(
    dst_fti = dst_fti_2026K3
  )
)


# ============================================================
# 8. Vis de endelige predictions
# ============================================================

print(prediction_di_2026K3)
print(prediction_dst_2026K3)


# 95 % prediction interval for DI-modellen
predict(
  model_di_22,
  newdata = data.frame(
    di_fti = di_fti_2026K3
  ),
  interval = "prediction",
  level = 0.95
)

# 95 % prediction interval for DST-modellen
predict(
  model_dst_22,
  newdata = data.frame(
    dst_fti = dst_fti_2026K3
  ),
  interval = "prediction",
  level = 0.95
)