library(tidyverse)

# 5.4 - Find available countries/areas for the relevant series

available_geo_5_4 <- raw_data %>%
  filter(
    freq == "Q",
    unit == "CLV20_MEUR",
    s_adj == "SCA",
    na_item == "P31_S14_S15"
  ) %>%
  distinct(geo) %>%
  arrange(geo)

available_geo_5_4

print(available_geo_5_4, n = Inf)


# remove Euro Area and EU aggregates because
# we want to compare individual countries.

consumption_5_4 <- raw_data %>%
  filter(
    freq == "Q",
    unit == "CLV20_MEUR",
    s_adj == "SCA",
    na_item == "P31_S14_S15",
    !geo %in% c(
      "EA", "EA12", "EA19",
      "EA20", "EA21", "EU27_2020"
    )
  )

consumption_5_4

#list of individual countries

# Check which individual countries are included in the dataset

consumption_5_4 %>%
  distinct(geo) %>%
  arrange(geo) %>%
  print(n = Inf)


# We check whether each country has data from 2019-Q4 to 2026-Q3.
# 2019-Q4 is needed to calculate the growth rate for 2020-Q1.

data_coverage_5_4 <- consumption_5_4 %>%
  filter(
    TIME_PERIOD >= "2019-Q4",
    TIME_PERIOD <= "2026-Q3"
  ) %>%
  group_by(geo) %>%
  summarise(
    first_quarter = min(TIME_PERIOD),
    latest_quarter = max(TIME_PERIOD),
    observations = n()
  ) %>%
  arrange(geo)

print(data_coverage_5_4, n = Inf)


# We compare each quarter with the immediately previous quarter.
# lag(values, 1) therefore gives quarter-to-quarter growth.

growth_5_4 <- consumption_5_4 %>%
  arrange(geo, TIME_PERIOD) %>%
  group_by(geo) %>%
  mutate(
    quarterly_growth = (values / lag(values, 1) - 1) * 100
  ) %>%
  ungroup()

growth_5_4


# We use 2020-Q1 to 2026-Q1 because 2026-Q1 is the latest
# quarter available for all countries in our dataset.

growth_period_5_4 <- growth_5_4 %>%
  filter(
    TIME_PERIOD >= "2020-Q1",
    TIME_PERIOD <= "2026-Q1"
  )

 growth_period_5_4

 # Check the number of growth observations for each country
 
 growth_period_5_4 %>%
   group_by(geo) %>%
   summarise(
     observations = sum(!is.na(quarterly_growth))
   ) %>%
   arrange(geo) %>%
   print(n = Inf) 

 
 # Calculate average quarterly real growth for each country
 # We take the mean of the 25 quarterly growth rates for each country.
 
 average_growth_5_4 <- growth_period_5_4 %>%
   group_by(geo) %>%
   summarise(
     average_growth = mean(quarterly_growth, na.rm = TRUE)
   ) %>%
   arrange(average_growth) 

 average_growth_5_4 
 
 # Show all countries from lowest to highest average growth
 
 print(average_growth_5_4, n = Inf)
 
 # STEP 9 – Graph of average quarterly real growth
 # Countries are sorted by average growth, making it easy to see
 # which country had the lowest average quarterly real growth.
 
 # STEP 9 – Graph of average quarterly real growth
 
 ggplot(average_growth_5_4,
        aes(x = reorder(geo, average_growth),
            y = average_growth)) +
   
   geom_col(fill = "steelblue") +
   
   geom_text(
     aes(label = sprintf("%.2f%%", average_growth)),
     hjust = -0.15,
     size = 2.3
   ) +
   
   coord_flip() +
   
   labs(
     title = "Average quarterly real consumption growth by country",
     subtitle = "Q1 2020 – Q1 2026",
     x = "Country",
     y = "Average quarterly real growth (%)",
     caption = "Source: Eurostat. Own calculations."
   ) +
   
   theme_minimal() +
   
   theme(
     axis.text.y = element_text(size = 6.5),
     axis.text.x = element_text(size = 7),
     axis.title = element_text(size = 8),
     plot.title = element_text(size = 11, face = "bold"),
     plot.subtitle = element_text(size = 8),
     plot.caption = element_text(size = 6),
     panel.grid.major.y = element_blank()
   )
 
