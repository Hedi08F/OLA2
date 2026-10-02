#smaller inspection DF

corona_check <- growth_updated %>%
  filter(
    TIME_PERIOD >= "2018-Q1",
    TIME_PERIOD <= "2023-Q4"
  )

corona_check

library(ggplot2)

ggplot(corona_check,
       aes(x = TIME_PERIOD,
           y = real_growth,
           group = geo,
           color = geo)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Annual real consumption growth around the Corona crisis",
    x = "Quarter",
    y = "Annual real growth (%)",
    color = "Country"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1)
  )

#remove corona outlier

growth_no_covid <- growth_updated %>%
  filter(
    !(TIME_PERIOD >= "2020-Q1" & #! means NOT
        TIME_PERIOD <= "2021-Q4")
  )

growth_no_covid

# recalculate avarage without corona

average_no_covid <- growth_no_covid %>%
  group_by(geo) %>%
  summarise(
    avg_no_covid = mean(real_growth, na.rm = TRUE)
  )

average_no_covid


#country most effected by corona
covid_effect <- average_growth %>%
  select(geo, avg_with_covid = avg_real_growth) %>%
  left_join(average_no_covid, by = "geo") %>%
  mutate(
    difference = avg_no_covid - avg_with_covid
  ) %>%
  arrange(desc(difference))

covid_effect

#take our existing covid_effect table and keep only three columns:

covid_comparison <- covid_effect %>%
  select(geo, avg_with_covid, avg_no_covid)

#reorganizes the table. Puts "with" and "without" underneath each other

covid_comparison_long <- covid_comparison %>%
  tidyr::pivot_longer(
    cols = c(avg_with_covid, avg_no_covid),
    names_to = "scenario",
    values_to = "average_growth"
  )

#create a simple table out of covid_effect

covid_comparison <- covid_effect %>%
  select(geo, avg_with_covid, avg_no_covid)

covid_comparison_long <- covid_comparison %>%
  tidyr::pivot_longer(
    cols = c(avg_with_covid, avg_no_covid),
    names_to = "scenario",
    values_to = "average_growth"
  )

covid_comparison_long

ggplot(covid_comparison_long,
       aes(x = geo,
           y = average_growth,
           fill = scenario)) +
  geom_col(position = "dodge") +
  labs(
    title = "Average real consumption growth with and without the Corona period",
    x = "Country",
    y = "Average annual real growth (%)",
    fill = "Scenario",
    caption = "Source: Eurostat, National Accounts (nama_10_gdp)."
  ) +
  theme_minimal()

