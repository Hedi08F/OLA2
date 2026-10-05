#group by country → take all its real_growth values → calculate the mean.
library(dplyr)

average_growth <- growth_updated %>%
  group_by(geo) %>%
  summarise(
    avg_real_growth = mean(real_growth, na.rm = TRUE)
  ) #Remove/ignore NA values when calculating the average.

average_growth

#sort from highest to lowest
average_growth <- average_growth %>%
  arrange(desc(avg_real_growth))

average_growth

ggplot(average_growth,
       aes(x = reorder(geo, avg_real_growth),
           y = avg_real_growth)) +

  geom_col(fill = "steelblue") +

  geom_text(
    aes(label = sprintf("%.2f%%", avg_real_growth)),
    hjust = 1.2,
    color = "white",
    size = 4
  ) +

  coord_flip() +

  labs(
    title = "Average annual real consumption growth by country",
    subtitle = "Q1 2000 – Q3 2026",
    x = "Country",
    y = "Average annual real growth (%)",
    caption = "Source: Eurostat. Own calculations."
  ) +

  theme_minimal()
