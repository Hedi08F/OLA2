# OLA2 – Kør alle scripts i den rigtige rækkefølge
#
# Sådan bruges filen:
# 1) Session -> Restart R (så ingen gamle objekter ligger i hukommelsen)
# 2) Sæt arbejdsmappen til projektmappen, fx:
#    setwd("C:/Users/45715/DALProject/OLA2")
# 3) Kør hele filen. Til sidst vises en tabel med OK eller FEJL for hvert script.
#
# Hvert script køres inde fra sin egen mappe (chdir = TRUE), så det finder
# sine datafiler og gemmer sine figurer det rigtige sted.

# Liste over scripts: mappe og filnavn i den rækkefølge, de skal køres
scripts <- data.frame(
  mappe = c(
    "opgave 1", "opgave 1",
    "opgave 2", "opgave 2", "opgave 2", "opgave 2", "opgave 2", "opgave 2",
    "opgave 2", "opgave 2",
    "opgave 3", "opgave 3", "opgave 3", "opgave 3", "opgave 3",
    "opgave 4", "opgave 4", "opgave 4", "opgave 4", "opgave 4",
    "opgave 5", "opgave 5",
    "opgave 2"
  ),
  fil = c(
    "OLA2_opgave_1.R", "OLA2_opgave_1_figur.R",
    "OLA2_opgave_2_1.R", "OLA2_opgave_2_1_afproevning.R", "OLA2_opgave_2_1_figur.R",
    "OLA2_opgave_2_2.R", "OLA2_opgave_2_2_validering.R", "OLA2_opgave_2_2_validering_figur.R",
    "OLA2_opgave_2_4_opdatering.R", "OLA2_opgave_2_4_figur.R",
    "OLA2_opgave_3_1.R", "OLA2_opgave_3_2.R", "OLA2_opgave_3_3.R", "OLA2_opgave_3_4.R",
    "OLA2_opgave_3_figur.R",
    "OLA2-opgave-4-1.R", "OLA2-opgave-4-2.R", "OLA2_opgave_4_3.R", "OLA2_opgave_4_4.R",
    "OLA2_opgave_4_figur.R",
    "OLA2_opgave_5.R", "OLA2_opgave_5_figurer.R",
    "OLA2_opgave_2_2_følsomhed_2007.R" 
  )
)

# Kontrol før start: findes alle filerne?
scripts$findes <- file.exists(file.path(scripts$mappe, scripts$fil))
scripts[!scripts$findes, ]          # skal være tom
stopifnot(all(scripts$findes))

# Kør scripts ét ad gangen og gem OK eller fejlbeskeden
scripts$resultat <- NA

for (nr in 1:nrow(scripts)) {
  sti <- file.path(scripts$mappe[nr], scripts$fil[nr])
  cat("\nKører:", sti, "\n")
  scripts$resultat[nr] <- tryCatch({
    source(sti, encoding = "UTF-8", chdir = TRUE)
    "OK"
  }, error = function(e) paste("FEJL:", conditionMessage(e)))
}

# Samlet status
print(scripts[, c("mappe", "fil", "resultat")], right = FALSE)


# Gem rådata fra DST med hentedato ----------------------------------------------
# FORV1, NKHC1, NAN1 og NKHC021 hentes direkte fra DST's API, når scripts køres.
# Her gemmes præcis de data, som denne kørsel brugte, så rapportens tal kan
# genskabes, selv om DST senere reviderer. Filen gemmes kun, hvis alt gav OK.

if (all(scripts$resultat == "OK")) {
  dir.create("raadata", showWarnings = FALSE)
  raadata_dst <- list(
    FORV1                    = forv_raw,        # opgave 2 og 3: F1, F2, F4, F9, F10
    FORV1_alle               = tillid,          # opgave 4.4: alle indikatorer
    NKHC1_privatforbrug      = privat_raw,      # opgave 2.1
    NKHC1_husholdninger      = hush_raw,        # opgave 2.2 og 3
    NKHC1_ikke_saesonkorr    = privat_nsa_raw,  # afprøvning i 2.1
    NAN1                     = nan1,            # kontrol i 2.4
    NKHC021_loebende_priser  = kr_data,         # opgave 4.3
    NKHC021_2020_priser      = real_data        # opgave 4.3 og 4.4
  )
  attr(raadata_dst, "hentet") <- Sys.time()
  fil <- paste0("raadata/raadata_DST_", Sys.Date(), ".rds")
  saveRDS(raadata_dst, fil)
  cat("Rådata gemt i", fil, "\n")
}
