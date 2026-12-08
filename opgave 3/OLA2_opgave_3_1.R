# Opgave 3.1 – Modellens forudsigelser

library(dplyr)

# Kør opgave 2.1 og 2.2, hvis modellerne ikke allerede findes.
if (!exists("model_di_22")) {
  source("../opgave 2/OLA2_opgave_2_1.R", encoding = "UTF-8", chdir = TRUE)
  source("../opgave 2/OLA2_opgave_2_2.R", encoding = "UTF-8", chdir = TRUE)
}


# Beregn de estimerede værdier (Ŷ) for hvert kvartal
# med henholdsvis DI- og DST-modellen.

data_hush <- data_hush %>%
  mutate(
    vækst_hat_DI = predict(model_di_22),
    vækst_hat_DST = predict(model_dst_22)
  )

# Gem de relevante resultater i en separat tabel.
resultat_3_1 <- data_hush %>%
  select(
    kvartal,
    vækst,
    vækst_hat_DI,
    vækst_hat_DST
  )

# Vis de seneste 10 kvartaler.
resultat_3_1 %>%
  tail(10) %>%
  knitr::kable(
    digits = 2,
    col.names = c(
      "Kvartal",
      "Faktisk vækst",
      "Estimeret vækst (DI)",
      "Estimeret vækst (DST)"
    ),
    caption = paste(
      "Estimerede værdier for den årlige realvækst",
      "i husholdningernes forbrug – seneste 10 kvartaler"
    )
  )
