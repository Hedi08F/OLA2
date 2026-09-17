
# OLA2 - Opgave 2.1
# Forbrugertillidsindikatorer og forbrugsvækst

# Formål
# 1) Genskabe DI's forbrugertillidsindikator (DI-FTI) som
#    beskrevet i Baum (2016), boks 1.
# 2) Kontrollere vores fremgangsmåde mod artiklens periode
#    2000K1-2016K2.
# 3) Opdatere analysen til 2026K2 og vurdere, om DI-FTI
#    fortsat forklarer forbrugsvæksten bedre end DST's
#    officielle indikator.
#
# Datakilder
# ----------
# FORV1  - Forbrugerforventninger, månedlige nettotal
# NKHC1  - Nationalregnskab, kvartalsvist forbrug
# Begge hentet via Danmarks Statistiks API med pakken dkstat.
#
# Tre datasæt, tre spørgsmål
# --------------------------
# kontrol      privatforbrug, 2000K1-2016K2
#              Genskaber vi artiklens resultat?
#
# # data_privat  privatforbrug, 2000K1-2026K2
#              Bruges til at undersøge, om DI-FTI fortsat
#              har en stærkere sammenhæng med forbrugsvæksten
#              end DST-FTI. Den afhængige variabel holdes
#              uændret, så sammenligningen mellem perioderne
#              ikke påvirkes af et skift i forbrugsdefinition.
#
# data_hush    husholdningernes forbrugsudgifter, 2000K1-2026K2
#              Den variabel, opgaveformuleringen angiver.
#              Grundlag for opgave 2.2 og opgave 3.
#
# Perioder
# --------
# Forbrug hentes fra 1999K1, fordi den årlige vækst i 2000K1
# kræver værdien fra 1999K1. De fire kvartaler i 1999 falder
# ud igen ved merge.
# Tillid hentes fra 2000K1, som er artiklens startpunkt.
# Begge slutter i 2026K2, det sidste kvartal med fuldt
# dækkede data i begge kilder.


library(dkstat)



# 1. Undersøg tabellen med forbrugerforventninger

# dst_meta henter tabellens beskrivelse uden at hente data.
# Vi bruger den til at finde de præcise indikatortekster,
# som API'et forventer i forespørgslen.
forv_meta <- dst_meta(
  table = "FORV1",
  lang = "da"
)

# Undersøgelsen indeholder 12 spørgsmål plus det samlede indeks.
print(forv_meta$values$INDIKATOR)



# 2. Vælg de indikatorer, vi skal bruge

# DI-FTI er ifølge Baum (2016), boks 1, et simpelt gennemsnit
# af fire spørgsmål. Vi har matchet artiklens spørgsmålstekster
# med tabellens koder:

#   F2  familiens økonomiske situation i dag
#   F4  Danmarks økonomiske situation i dag
#   F9  større forbrugsgoder - fordelagtigt for øjeblikket
#   F10 større forbrugsgoder - inden for de næste 12 mdr.

# F1 er DST's officielle indikator, som vi sammenligner med.
# DST's indikator består af F2, F3, F4, F5 og F9. Forskellen
# er altså, at DI har udeladt F3 og F5 og i stedet medtaget F10.
di_koder <- c("F1", "F2", "F4", "F9", "F10")

valgte <- forv_meta$values$INDIKATOR[
  forv_meta$values$INDIKATOR$id %in% di_koder,
]

print(valgte)


# 3. Hent forbrugerforventninger


# "*" betyder alle tilgængelige måneder. Vi afgrænser bagefter
# i R i stedet for i forespørgslen, så vi kan se, hvor langt
# datasættet faktisk rækker.
forv_filter <- list(
  INDIKATOR = valgte$text,
  Tid = "*"
)

forv_raw <- dst_get_data(
  table = "FORV1",
  query = forv_filter,
  lang = "da"
)

print(max(forv_raw$TID))



# 4. Afgræns tillidsdata


# Start: 2000K1, samme startpunkt som artiklen.
# Slut: juni 2026. Juli og august 2026 findes, men ville give
# et 2026K3 med kun to måneder. Et ufuldstændigt kvartal kan
# ikke sammenlignes med de øvrige, og forbrugstallet for
# 2026K3 er alligevel ikke offentliggjort endnu.
forv_periode <- subset(
  forv_raw,
  TID >= as.Date("2000-01-01") &
    TID <= as.Date("2026-06-01")
)

# Forventet: 318 måneder pr. indikator
# (26 hele år 2000-2025, plus januar-juni 2026).
print(table(forv_periode$INDIKATOR))

stopifnot(
  !anyNA(forv_periode$value),
  !anyDuplicated(forv_periode[, c("INDIKATOR", "TID")])
)



# 5. Omregn månedlige tal til kvartalsgennemsnit

# Tillidsdata er månedlige, forbrugsdata er kvartalsvise.
# De kan ikke sammenlignes direkte, så vi lægger de tre
# måneder i hvert kvartal sammen til ét gennemsnit.

# ceiling(måned / 3) giver kvartalsnummeret:
# januar-marts -> 1, april-juni -> 2, juli-september -> 3,
# oktober-december -> 4.
forv_periode$kvartal <- paste0(
  format(forv_periode$TID, "%Y"),
  "K",
  ceiling(as.integer(format(forv_periode$TID, "%m")) / 3)
)

# Hvert kvartal skal indeholde præcis tre måneder pr.
# indikator. Uden denne kontrol ville aggregate() beregne
# et gennemsnit af fx to måneder uden at advare os.
antal_måneder <- with(forv_periode, table(INDIKATOR, kvartal))

stopifnot(all(antal_måneder == 3))

forv_kvartal <- aggregate(
  value ~ INDIKATOR + kvartal,
  data = forv_periode,
  FUN = mean
)


# 6. Giv indikatorerne korte navne

# Indikatorteksten fra API'et starter med koden, fx
# "F2 Familiens økonomiske situation i dag, ...".
# sub(" .*", "", x) fjerner alt fra det første mellemrum
# og efterlader koden.
kode <- sub(" .*", "", forv_kvartal$INDIKATOR)

navne <- c(
  F1  = "dst_fti",
  F2  = "familie_nu",
  F4  = "danmark_nu",
  F9  = "køb_nu",
  F10 = "køb_fremtid"
)

forv_kvartal$navn <- unname(navne[kode])

# Hvis en kode ikke findes i navne, bliver navnet NA.
# Så er noget galt med matchningen, og vi stopper.
stopifnot(!anyNA(forv_kvartal$navn))

# Fra lang til bred form: én række pr. kvartal,
# én kolonne pr. indikator.
tillid <- tidyr::pivot_wider(
  forv_kvartal,
  id_cols = kvartal,
  names_from = navn,
  values_from = value
)

# Tekstsortering af formatet ÅÅÅÅKn er kronologisk,
# fordi året står først og kvartalstallet er ét ciffer.
tillid <- tillid[order(tillid$kvartal), ]

print(head(tillid))
print(nrow(tillid))


# 7. Byg DI's forbrugertillidsindikator

# Baum (2016) beskriver DI-FTI som et simpelt gennemsnit,
# altså uden vægte: alle fire spørgsmål tæller lige meget.
di_spørgsmål <- c(
  "familie_nu",
  "danmark_nu",
  "køb_nu",
  "køb_fremtid"
)

tillid$di_fti <- rowMeans(tillid[, di_spørgsmål])

print(head(tillid[, c("kvartal", "di_fti", "dst_fti")]))


# 8. Hent forbrugsdata

# Vi henter to forbrugsserier, fordi de svarer på hver sit
# spørgsmål:

#   Privatforbrug (P31S1M)
#     bruges til sammenligningen med Baum (2016), fordi
#     artiklen gennemgående omtaler privatforbruget. Ved at
#     bruge samme serie i både kontrollen og den opdaterede
#     analyse er tidsperioden det eneste, der ændrer sig.
#     Det er nødvendigt for at kunne svare på, om DI-FTI
#     "fortsat" er bedre.
#
#   Husholdningernes forbrugsudgifter (P31S14)
#     er den afhængige variabel, som overskriften på opgave 2
#     og teksten i opgave 2.2 specificerer. Den bruges til
#     forudsigelsen og til opgave 3.
#
# Fælles for begge:
#   Kædede værdier: prisudviklingen er trukket ud, så vi måler
#   ændringen i mængden af forbrug og ikke i prisniveauet.
#   Nødvendigt, når vi undersøger realvækst.
#
#   Sæsonkorrigeret: faste sæsonudsving er fjernet, så fx
#   julehandlen ikke giver et kunstigt højt 4. kvartal hvert år.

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

privat_raw <- hent_forbrug("Privatforbrug")
hush_raw <- hent_forbrug("Husholdningernes forbrugsudgifter")

print(max(privat_raw$TID))
print(max(hush_raw$TID))


# 9. Beregn årlig realvækst

# Samme behandling af begge serier, så forskellen mellem dem
# kun ligger i valget af forbrugsart.

beregn_vækst <- function(raw) {
  # 1999 er kun med for at kunne beregne væksten i 2000.
  # Slutpunkt 2026K2, sidste offentliggjorte kvartal.
  periode <- subset(
    raw,
    TID >= as.Date("1999-01-01") &
      TID <= as.Date("2026-04-01")
  )
  
  periode <- periode[order(periode$TID), ]
  
  # lag(n = 4) tæller fire RÆKKER tilbage, ikke fire kvartaler.
  # Det er kun det samme, hvis rækken er ubrudt. Vi omregner
  # hver dato til et løbende kvartalsnummer og kontrollerer,
  # at forskellen mellem nabokvartaler altid er 1.
  kvartalsnummer <- (
    as.integer(format(periode$TID, "%Y")) * 4L +
      (as.integer(format(periode$TID, "%m")) - 1L) %/% 3L
  )
  
  stopifnot(
    !anyNA(periode$value),
    all(diff(kvartalsnummer) == 1L)
  )
  
  # Årlig realvækst sammenligner et kvartal med SAMME kvartal
  # året før, ikke med det foregående kvartal. Derfor lag 4.
  periode$året_før <- dplyr::lag(periode$value, n = 4)
  
  periode$vækst <- (
    periode$value / periode$året_før - 1
  ) * 100
  
  periode$kvartal <- paste0(
    format(periode$TID, "%Y"),
    "K",
    ceiling(as.integer(format(periode$TID, "%m")) / 3)
  )
  
  periode
}

privat_periode <- beregn_vækst(privat_raw)
hush_periode <- beregn_vækst(hush_raw)

# De første fire rækker har NA, fordi 1998 ikke er hentet.
print(head(privat_periode[, c("kvartal", "value", "vækst")], 8))



# 10. Saml de tre datasæt

# merge beholder kun kvartaler, der findes i begge tabeller.
# Derfor falder 1999 automatisk ud - de fire kvartaler var kun
# nødvendige for at beregne væksten i 2000.

saml <- function(tillid, forbrug) {
  df <- merge(
    tillid,
    forbrug[, c("kvartal", "vækst")],
    by = "kvartal",
    sort = TRUE
  )
  
  stopifnot(
    !anyDuplicated(df$kvartal),
    !anyNA(df[, c("vækst", "di_fti", "dst_fti")])
  )
  
  df
}


# 1) Artikelkontrol: privatforbrug, artiklens periode.
kontrol <- subset(
  saml(tillid, privat_periode),
  kvartal >= "2000K1" & kvartal <= "2016K2"
)

# 2) Opdateret artikelanalyse: privatforbrug, hele perioden.
#    Kun tidsperioden adskiller denne fra kontrollen.
data_privat <- saml(tillid, privat_periode)

# 3) OLA-analysen: husholdningernes forbrugsudgifter.
#    Bruges til opgave 2.2 og opgave 3.
data_hush <- saml(tillid, hush_periode)

# 2000K1-2016K2 er 66 kvartaler, 2000K1-2026K2 er 106.
stopifnot(
  nrow(kontrol) == 66,
  nrow(data_privat) == 106,
  nrow(data_hush) == 106
)

print(c(
  kontrol = nrow(kontrol),
  privat = nrow(data_privat),
  husholdninger = nrow(data_hush)
))



# 11. Sammenlign de to indikatorer

# Begge indikatorer indgår i hver sin SIMPLE regression med
# én forklarende variabel. At DI-FTI er bygget af fire
# spørgsmål gør den ikke til en multipel model: gennemsnittet
# tages først, og resultatet er én kolonne.

#   vækst = b0 + b1 * indikator + fejlled

# I en simpel regression med konstantled gælder R² = r².

sammenlign <- function(df, indikator) {
  formel <- reformulate(
    termlabels = indikator,
    response = "vækst"
  )
  
  model <- lm(formel, data = df)
  
  c(
    korrelation = cor(df[[indikator]], df$vækst),
    forklaringsgrad = summary(model)$r.squared
  )
}

# Modeller på privatforbrug over hele perioden. Det er disse,
# der svarer på, om DI-FTI "fortsat" er bedre end DST-FTI,
# fordi de bruger samme serie som artikelkontrollen.
model_di_privat <- lm(vækst ~ di_fti, data = data_privat)
model_dst_privat <- lm(vækst ~ dst_fti, data = data_privat)

# Modeller på husholdningernes forbrugsudgifter over hele
# perioden. Bruges i opgave 2.1 til at vise resultatet for
# den variabel, opgaven specificerer.

# BEMÆRK: disse er IKKE prediktionsmodellerne til opgave 2.2.
# Estimationsperioden dér skal slutte før målkvartalet,
# ellers er forudsigelsen ikke en forudsigelse. Modellen
# fastlægges, når målkvartalet er afklaret.
model_di_hush_fuld <- lm(vækst ~ di_fti, data = data_hush)
model_dst_hush_fuld <- lm(vækst ~ dst_fti, data = data_hush)




# Figur som i Baum (2016)
# DI-FTI og årlig realvækst i privatforbruget
# 2000K1-2016K2

# Én x-position for hvert kvartal.
x <- seq_len(nrow(kontrol))

# Gem de normale grafikindstillinger,
# så de kan gendannes bagefter.
gamle_indstillinger <- par(no.readonly = TRUE)

# Ekstra plads i højre side til den anden y-akse.
par(mar = c(5, 4.5, 4, 4.5))


# 1. Årlig realvækst i privatforbruget
#    Tegnes som søjler og aflæses på HØJRE akse.


plot(
  x,
  kontrol$vækst,
  type = "n",
  ylim = c(-8, 8),
  xlim = c(0.5, nrow(kontrol) + 0.5),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

# Søjler omkring nul.
rect(
  xleft = x - 0.32,
  ybottom = 0,
  xright = x + 0.32,
  ytop = kontrol$vækst,
  col = "deepskyblue3",
  border = NA
)

# Højre y-akse: pct.
axis(
  side = 4,
  at = c(-8, -5, -3, 0, 3, 5, 8)
)

mtext(
  "Pct.",
  side = 4,
  line = 2.5
)



# 2. DI's forbrugertillidsindikator
#    Tegnes som linje og aflæses på VENSTRE akse.


par(new = TRUE)

plot(
  x,
  kontrol$di_fti,
  type = "l",
  lwd = 2,
  col = "grey40",
  ylim = c(-25, 25),
  xlim = c(0.5, nrow(kontrol) + 0.5),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

# Venstre y-akse: nettotal.
axis(
  side = 2,
  at = c(-25, -17, -8, 0, 8, 17, 25)
)

mtext(
  "Nettotal",
  side = 2,
  line = 2.5
)

# Vandret nul-linje.
abline(
  h = 0,
  col = "grey75",
  lwd = 1
)



# 3. X-akse: ét mærke pr. år ligesom i artiklen

år <- 2000:2016

# Første kvartal i hvert år.
år_position <- match(
  paste0(år, "K1"),
  kontrol$kvartal
)

# Fjern evt. år, der ikke findes i datasættet.
gyldig <- !is.na(år_position)

axis(
  side = 1,
  at = år_position[gyldig],
  labels = sprintf("%02d", år[gyldig] %% 100),
  las = 1,
  cex.axis = 0.8
)


# 4. Titel og signaturforklaring

title(
  main = "DI's forbrugertillidsindikator følger i højere grad privatforbruget",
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
  col = c("grey40", "deepskyblue3"),
  lty = c(1, NA),
  lwd = c(2, NA),
  pch = c(NA, 15),
  pt.cex = 1.3,
  bty = "n",
  xpd = TRUE,
  cex = 0.75
)

# Gendan grafikindstillingerne.
par(gamle_indstillinger)

# Opdateret figur som i Baum (2016)
# DI-FTI og årlig realvækst i privatforbruget
# 2000K1-2026K2

# Én x-position for hvert kvartal.
x_privat <- seq_len(nrow(data_privat))

# Gem grafikindstillingerne.
gamle_indstillinger <- par(no.readonly = TRUE)

# Ekstra plads til højre y-akse og signaturforklaring.
par(mar = c(5, 4.5, 4, 4.5))


# 1. Årlig realvækst i privatforbruget
#    Søjler - aflæses på HØJRE akse.

plot(
  x_privat,
  data_privat$vækst,
  type = "n",
  ylim = c(-10, 10),
  xlim = c(0.5, nrow(data_privat) + 0.5),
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

# Højre y-akse: pct.
axis(
  side = 4,
  at = c(-10, -5, 0, 5, 10)
)

mtext(
  "Pct.",
  side = 4,
  line = 2.5
)


# 2. DI's forbrugertillidsindikator
#    Linje - aflæses på VENSTRE akse.

par(new = TRUE)

plot(
  x_privat,
  data_privat$di_fti,
  type = "l",
  lwd = 2,
  col = "grey40",
  ylim = c(-40, 25),
  xlim = c(0.5, nrow(data_privat) + 0.5),
  axes = FALSE,
  xlab = "",
  ylab = ""
)

# Venstre y-akse: nettotal.
axis(
  side = 2,
  at = c(-40, -30, -20, -10, 0, 10, 20)
)

mtext(
  "Nettotal",
  side = 2,
  line = 2.5
)

# Vandret nul-linje.
abline(
  h = 0,
  col = "grey75",
  lwd = 1
)

# 3. X-akse: ét mærke pr. år

år_opdateret <- 2000:2026

år_position_opdateret <- match(
  paste0(år_opdateret, "K1"),
  data_privat$kvartal
)

gyldig_opdateret <- !is.na(år_position_opdateret)

axis(
  side = 1,
  at = år_position_opdateret[gyldig_opdateret],
  labels = sprintf("%02d", år_opdateret[gyldig_opdateret] %% 100),
  las = 2,
  cex.axis = 0.7
)


# 4. Titel og signaturforklaring


title(
  main = "DI-FTI og årlig realvækst i privatforbruget, 2000K1-2026K2",
  cex.main = 0.95
)

mtext(
  "Opdatering af analysen i Baum (2016)",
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
  col = c("grey40", "deepskyblue3"),
  lty = c(1, NA),
  lwd = c(2, NA),
  pch = c(NA, 15),
  pt.cex = 1.3,
  bty = "n",
  xpd = TRUE,
  cex = 0.75
)

# Gendan grafikindstillingerne.
par(gamle_indstillinger)

# 12. Resultattabel

# Tabellen beregnes direkte fra modellerne, så den følger med,
# hvis perioden eller datagrundlaget ændres.

lav_resultatrække <- function(df, indikator, analyse, periode, y, indikatornavn) {
  tal <- sammenlign(df, indikator)
  
  data.frame(
    analyse = analyse,
    periode = periode,
    y = y,
    indikator = indikatornavn,
    antal = nrow(df),
    korrelation = unname(tal["korrelation"]),
    forklaringsgrad = unname(tal["forklaringsgrad"])
  )
}

resultat <- rbind(
  lav_resultatrække(
    kontrol, "di_fti",
    "Artikelkontrol", "2000K1-2016K2", "Privatforbrug", "DI-FTI"
  ),
  lav_resultatrække(
    kontrol, "dst_fti",
    "Artikelkontrol", "2000K1-2016K2", "Privatforbrug", "DST-FTI"
  ),
  lav_resultatrække(
    data_privat, "di_fti",
    "Opdateret", "2000K1-2026K2", "Privatforbrug", "DI-FTI"
  ),
  lav_resultatrække(
    data_privat, "dst_fti",
    "Opdateret", "2000K1-2026K2", "Privatforbrug", "DST-FTI"
  ),
  lav_resultatrække(
    data_hush, "di_fti",
    "OLA-variabel", "2000K1-2026K2", "Husholdninger", "DI-FTI"
  ),
  lav_resultatrække(
    data_hush, "dst_fti",
    "OLA-variabel", "2000K1-2026K2", "Husholdninger", "DST-FTI"
  )
)

resultat_visning <- resultat
resultat_visning$korrelation <- round(resultat$korrelation, 4)
resultat_visning$forklaringsgrad <- round(resultat$forklaringsgrad, 4)

print(resultat_visning, row.names = FALSE)


# 13. Følsomhedsanalyse

# Vores kontroltal rammer ikke artiklens præcise værdier
# (0,73 og 0,54 for DI-FTI). Vi har afprøvet de valg, der
# kunne forklare forskellen. Afprøvet for 2000K1-2016K2, DI-FTI:

#   Privatforbrug, sæsonkorrigeret       r = 0,6701  R² = 0,4491
#   Husholdningernes forbrugsudgifter    r = 0,6667  R² = 0,4445
#   Privatforbrug, ikke sæsonkorrigeret  r = 0,6640  R² = 0,4409
#   Sidste måned i kvartalet i stedet
#     for kvartalsgennemsnit             r = 0,6493  R² = 0,4216
#   Slutpunkt 2015K4 i stedet for 2016K2 r = 0,6700  R² = 0,4489

# Ingen af valgene lukker afstanden til artiklens tal, og
# kvartalsgennemsnittet klarer sig bedre end sidste måned.
# Retningen og rangordenen fra artiklen genskabes, men ikke
# de præcise værdier. Det kan skyldes revision af national-
# regnskabet siden 2016 eller metodedetaljer, som artiklen
# ikke oplyser.