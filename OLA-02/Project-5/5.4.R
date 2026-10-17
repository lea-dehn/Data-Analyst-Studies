# unique = shows values in a column
unique(raw_data$s_adj)


library(tidyverse)


# SCA = seasonally and calendar adjusted because we compare consecutive quarters

consumption_5_4 <- raw_data %>%
  filter(
    freq == "Q",
    unit == "CLV20_MEUR",
    s_adj == "SCA",
    na_item == "P31_S14_S15",
    geo %in% countries
  )

consumption_5_4


# Calculate quarterly real growth by comparing each quarter
# with the previous quarter for each country.

# Calculate quarterly real growth by comparing each quarter
# with the previous quarter for each country.

growth_5_4 <- consumption_5_4 %>%
  arrange(geo, TIME_PERIOD) %>%
  group_by(geo) %>%
  mutate(
    quarterly_growth = (values / lag(values, 1) - 1) * 100
  ) %>%
  ungroup()

growth_5_4
  
# Filter the quarterly real consumption growth
  
  # Keep observations from 2020-Q1 to the latest period, 2026-Q3
  
  growth_period_updated <- growth_5_4 %>%
  filter(
    TIME_PERIOD >= "2020-Q1",
    TIME_PERIOD <= "2026-Q2"
  )
  

growth_period_updated

#average growth by country

# Average growth by country

average_growth_5_4 <- growth_period_updated %>%
  group_by(geo) %>%
  summarise(
    average_growth = mean(quarterly_growth, na.rm = TRUE)
  )

average_growth_5_4

# Sort countries from lowest to highest average quarterly real growth

average_growth_5_4 <- average_growth_5_4 %>%
  arrange(average_growth)

average_growth_5_4

# graph

ggplot(
  average_growth_5_4,
  aes(
    x = reorder(geo, average_growth),
    y = average_growth,
    fill = geo == "DK"
  )
) +
  geom_col() +
  
  # Show percentage on each bar
  geom_text(
    aes(label = paste0(round(average_growth, 3), "%")),
    hjust = -0.15,
    size = 4
  ) +
  
  # Denmark blue, other countries grey
  scale_fill_manual(
    values = c(
      "TRUE" = "steelblue",
      "FALSE" = "grey70"
    ),
    guide = "none"
  ) +
  
  coord_flip() +
  
  # Extra room for percentage labels
  expand_limits(
    y = max(average_growth_5_4$average_growth) * 1.15
  ) +
  
  labs(
    title = "Gennemsnitlig kvartalsvis realvækst i husholdningernes forbrug",
    subtitle = "2020 Q1 – 2026 Q2",
    x = "Land",
    y = "Gennemsnitlig kvartalsvis realvækst (%)",
    caption = "Kilde: Eurostat, namq_10_gdp"
  ) +
  theme_minimal()
