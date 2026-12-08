# OLA2 – Opgave 2.1: Afprøvning og stabilitet
#
# Spørgsmål: Er DI-FTI stadig bedre end DST-FTI, og afhænger svaret af vores valg?
# 1) Afprøvning af datavalg i artiklens periode (2000K1-2016K2)
# 2) Stabilitet: holder resultatet i perioden EFTER artiklen (2016K3-2026K3)?
# Bruger objekter fra OLA2_opgave_2_1.R (tillid, forv_periode, kontrol, saml, beregn_vækst, sammenlign).

if (!exists("data_privat")) source("OLA2_opgave_2_1.R", encoding = "UTF-8")

# Hjælpefunktion: korrelation og R² for begge indikatorer i én række
begge <- function(df, navn) {
  di  <- sammenlign(df, "di_fti")
  dst <- sammenlign(df, "dst_fti")
  data.frame(variant = navn, kvartaler = nrow(df),
             r_DI = di[["korrelation"]],  R2_DI = di[["forklaringsgrad"]],
             r_DST = dst[["korrelation"]], R2_DST = dst[["forklaringsgrad"]])
}
artikel <- function(df) subset(df, kvartal >= "2000K1" & kvartal <= "2016K2")


# 1. AFPRØVNING AF DATAVALG (artiklens periode) 

# a) Husholdningernes forbrugsudgifter i stedet for privatforbrug
# b) Ikke-sæsonkorrigeret privatforbrug
# Den ikke-sæsonkorrigerede serie hentes direkte, så der kun kommer én serie.
privat_nsa_raw <- dst_get_data(table = "NKHC1", lang = "da",
  query = list(FORBRUGSART = "Privatforbrug", PRISENHED = "2020-priser, kædede værdier",
               SÆSON = "Ikke sæsonkorrigeret", Tid = "*"))
stopifnot(!anyDuplicated(privat_nsa_raw$TID))   # kontrol: én værdi pr. kvartal
privat_nsa <- beregn_vækst(privat_nsa_raw)

# c) Sidste måned i kvartalet i stedet for gennemsnittet af tre måneder
sidste <- subset(forv_periode, format(TID, "%m") %in% c("03", "06", "09", "12"))
sidste$navn <- unname(navne[sub(" .*", "", sidste$INDIKATOR)])
tillid_sidste <- tidyr::pivot_wider(as.data.frame(sidste[, c("kvartal", "navn", "value")]),
                                    names_from = navn, values_from = value)
tillid_sidste$di_fti <- rowMeans(tillid_sidste[, di_spørgsmål])

afproevning_2_1 <- rbind(
  begge(kontrol,                                    "Valgt: privatforbrug, sæsonkorr., gns. af 3 mdr."),
  begge(artikel(data_hush),                         "Husholdningernes forbrugsudgifter"),
  begge(artikel(saml(tillid, privat_nsa)),          "Privatforbrug, ikke sæsonkorrigeret"),
  begge(artikel(saml(tillid_sidste, privat_periode)), "Sidste måned i kvartalet")
)
afproevning_2_1$R2_forskel <- afproevning_2_1$R2_DI - afproevning_2_1$R2_DST
print(afproevning_2_1, digits = 3)


# 2. STABILITET OVER TID 
# Artiklen valgte DI-FTI ud fra data til 2016K2. Den ærlige test er derfor
# perioden efter artiklen, som indikatoren ikke er valgt ud fra.
efter <- subset(data_privat, kvartal >= "2016K3")
uden_corona <- subset(efter, !(kvartal >= "2020K1" & kvartal <= "2021K4"))

stabilitet_2_1 <- rbind(
  begge(kontrol,      "Artiklens periode 2000K1-2016K2"),
  begge(efter,        "Efter artiklen 2016K3-2026K3"),
  begge(uden_corona,  "Efter artiklen uden 2020K1-2021K4"),
  begge(data_privat,  "Hele perioden 2000K1-2026K3")
)
stabilitet_2_1$R2_forskel <- stabilitet_2_1$R2_DI - stabilitet_2_1$R2_DST
print(stabilitet_2_1, digits = 3)
