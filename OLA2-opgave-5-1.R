#packages retrieval 
install.packages("eurostat")
install.packages("tidyverse")

library(eurostat)
library(tidyverse)

#dataset inspection,non filtred to begin with

raw_data <- get_eurostat(
  "namq_10_gdp",
  time_format = "raw",
  type = "code"
)

raw_data
names(raw_data)

#unique = Shows me the different options in this column
unique(raw_data$freq)
unique(raw_data$unit)
unique(raw_data$s_adj)
unique(raw_data$na_item)

#define countries of interest (vector)

countries <- c(
  "DK", "BE", "NL", "SE", "AT",
  "DE", "FR", "IT", "ES"
)

countries

#keep observations that are quarterly, measured as real chain-linked volumes, 
#not seasonally adjusted, represent household + NPISH consumption, 
#and belong to one of our nine countries.

# Keep observations for the nine countries in our countries vector

consumption <- raw_data %>%
  filter(
    freq == "Q",
    unit == "CLV20_MEUR",
    s_adj == "NSA",
    na_item == "P31_S14_S15",
    geo %in% countries
  )

consumption

#How much has real consumption has grown compared with 
#the same quarter one year earlier.

consumption_growth <- consumption %>% #then
  arrange(geo, TIME_PERIOD) %>% #then
  group_by(geo) %>% #then
  mutate(   #create a new column
    real_growth = (values / lag(values, 4) - 1) * 100
  ) %>%
  ungroup()

#updated Dataset

growth_updated <- consumption_growth %>%
  filter(TIME_PERIOD >= "2000-Q1")

#how far does each country go? are the all there and reach 2026?

growth_updated %>%
  group_by(geo) %>%
  summarise(
    first_quarter = min(TIME_PERIOD),
    latest_quarter = max(TIME_PERIOD),
    observations = n()
  )

# Filter real consumption growth to the analysis period 2000-Q1 to 2026-Q2

growth_5_1 <- consumption_growth %>%
  filter(
    TIME_PERIOD >= "2000-Q1",
    TIME_PERIOD <= "2026-Q3"
  )

#plot
ggplot(
  growth_5_1,
  aes(
    x = TIME_PERIOD,
    y = real_growth,
    group = geo,
    color = geo
  )
) +
  geom_line() +
  labs(
    title = "Kvartalsvis årlig realvækst i husholdningernes forbrug",
    subtitle = "2000 Q1 – 2026 Q3",
    x = "Kvartal",
    y = "Årlig realvækst (%)",
    color = "Land",
    caption = "Kilde: Eurostat, namq_10_gdp."
  ) +
  scale_x_discrete(
    breaks = function(x) x[seq(1, length(x), by = 20)]
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )



