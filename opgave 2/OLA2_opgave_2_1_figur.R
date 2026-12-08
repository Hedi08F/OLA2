# OLA2 – Opgave 2.1: Figur 3 og Figur 4
# DI-FTI og årlig realvækst i privatforbruget.
# Bruger kontrol og data_privat fra OLA2_opgave_2_1.R.
#
# Begge figurer tegnes med samme funktion, så de ser ens ud.
# Søjlerne tegnes på venstre akse ganget med en fast faktor (skala).
# Derfor ligger nul på venstre og højre akse altid i samme højde.

if (!exists("data_privat")) source("OLA2_opgave_2_1.R", encoding = "UTF-8")

skala <- 4        # 10 nettopoint på venstre akse = 2,5 pct. på højre akse
blaa  <- "deepskyblue3"
graa  <- "grey40"

tegn_fti_figur <- function(df, titel, undertitel, fil) {

  # Venstre akse: dækker data med lidt luft; mærker ved hele 10'ere.
  vaerdier <- c(df$di_fti, df$vækst * skala, 0)
  y_lim   <- range(vaerdier) * 1.05
  y_ticks <- seq(floor(y_lim[1] / 10) * 10, ceiling(y_lim[2] / 10) * 10, by = 10)
  y_ticks <- y_ticks[y_ticks >= y_lim[1] & y_ticks <= y_lim[2]]
  x <- seq_len(nrow(df))

  tegn <- function() {
    par(mar = c(5.5, 5, 4, 5), cex.main = 1, cex.axis = 0.8)
    plot(x, df$di_fti, type = "n", ylim = y_lim,
         xlim = c(0.5, nrow(df) + 0.5), axes = FALSE, xlab = "", ylab = "")
    abline(h = y_ticks, col = "grey92")
    abline(h = 0, col = "grey60")

    # Søjler: årlig realvækst (omregnet til venstre akses skala)
    rect(x - 0.32, 0, x + 0.32, df$vækst * skala, col = blaa, border = NA)

    # Linje: DI-FTI
    lines(x, df$di_fti, lwd = 2, col = graa)

    # Akser
    axis(2, at = y_ticks, las = 1)
    axis(4, at = y_ticks, labels = format(y_ticks / skala, decimal.mark = ","), las = 1)
    mtext("Nettotal", side = 2, line = 3)
    mtext("Pct.", side = 4, line = 3)

    # År på x-aksen (vandret)
    aar <- as.integer(substr(df$kvartal, 1, 4))
    pos <- which(grepl("K1$", df$kvartal))
    axis(1, at = pos, labels = sprintf("%02d", aar[pos] %% 100), tick = FALSE, line = -0.5)

    title(main = titel)
    mtext(undertitel, side = 3, line = 0.4, adj = 0, cex = 0.75)
    legend("bottom", inset = c(0, -0.2), horiz = TRUE, bty = "n", xpd = TRUE, cex = 0.75,
           legend = c("DI-FTI (venstre akse)", "Årlig realvækst i privatforbruget (højre akse)"),
           col = c(graa, blaa), lty = c(1, NA), lwd = c(2, NA), pch = c(NA, 15), pt.cex = 1.2)
  }

  tegn()                                     # vis i RStudio
  png(fil, width = 9, height = 5, units = "in", res = 200)
  tegn()                                     # gem som billede
  dev.off()
  invisible(NULL)
}

# Figur 3 – kontrol af DI-analysen, 2000K1-2016K2
tegn_fti_figur(kontrol,
  titel = "DI-FTI og årlig realvækst i privatforbruget, 2000K1-2016K2",
  undertitel = "Kontrol af DI-analysen fra 2016",
  fil = "figur_3_di_fti_2000_2016.png")

# Figur 4 – opdatering, 2000K1-2026K3
tegn_fti_figur(data_privat,
  titel = "DI-FTI og årlig realvækst i privatforbruget, 2000K1-2026K3",
  undertitel = "Opdatering af DI-analysen fra 2016",
  fil = "figur_4_di_fti_2000_2026.png")
