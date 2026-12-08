# OLA2 – Følsomhedstest: modellerne fra 2.2 på perioden 2007K1–2026K3
#
# DST oplyser, at tal fra FORV1 før 2007 ikke er direkte sammenlignelige med
# senere tal. Vi gentager derfor de to modeller fra 2.2 på den kortere periode
# og sammenligner R² med hele perioden 2000K1–2026K3.
#
# Y = årlig realvækst i husholdningernes forbrugsudgifter
# X = DI-FTI eller DST-FTI

if (!exists("data_hush")) source("OLA2_opgave_2_1.R", encoding = "UTF-8")


# 1. Afgræns perioden -------------------------------------------------------------
# Kvartalerne er skrevet som "2007K1", så de kan sammenlignes som tekst.

data_2007 <- subset(data_hush, kvartal >= "2007K1")

range(data_2007$kvartal)   # skal være 2007K1 til 2026K3
nrow(data_2007)            # skal være 79


# 2. Estimér modellerne på begge perioder ----------------------------------------

model_di_hele  <- lm(vækst ~ di_fti,  data = data_hush)
model_dst_hele <- lm(vækst ~ dst_fti, data = data_hush)

model_di_2007  <- lm(vækst ~ di_fti,  data = data_2007)
model_dst_2007 <- lm(vækst ~ dst_fti, data = data_2007)


# 3. Sammenlign R² ----------------------------------------------------------------

foelsomhed_2007 <- data.frame(
  periode   = c("2000K1–2026K3", "2007K1–2026K3"),
  kvartaler = c(nrow(data_hush), nrow(data_2007)),
  R2_DI     = round(c(summary(model_di_hele)$r.squared,
                      summary(model_di_2007)$r.squared), 3),
  R2_DST    = round(c(summary(model_dst_hele)$r.squared,
                      summary(model_dst_2007)$r.squared), 3)
)
foelsomhed_2007$forskel <- foelsomhed_2007$R2_DI - foelsomhed_2007$R2_DST

foelsomhed_2007
