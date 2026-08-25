#
#
#
#
#
#
#
#
#| message: false
library(tidyverse)
library(readxl)
#
#
#
births <- read_excel("data/us_births_1994_2014.xlsx")
glimpse(births)
#
#
#
summary(births |> select(births, year))
#
#
#
#| cache: true
births_tibble <- read_excel("data/us_births_1994_2014.xlsx") |>
  mutate(day_of_week = factor(
    day_of_week,
    levels = c("Sun", "Mon", "Tues", "Wed", "Thurs", "Fri", "Sat"),
    ordered = TRUE
  ))
#
#
#
average_births_by_date <- births_tibble |>
  group_by(month, date_of_month) |>
  summarise(mean_births = mean(births), .groups = "drop")
#
#
#
average_births_by_date |>
  mutate(month = factor(month, levels = 12:1, labels = rev(month.name))) |>
  ggplot(aes(x = date_of_month, y = month, fill = mean_births)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_x_continuous(breaks = seq(1, 31, by = 5), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = 0.5)) +
  scale_fill_viridis_c(name = "Mean births") +
  labs(x = "Day of month", y = "Month") +
  theme_minimal()
#
#
#
christmas_data <- births_tibble |>
  filter(month == 12) |>
  group_by(year) |>
  summarise(
    christmas_births = births[date_of_month == 25],
    christmas_weekday = day_of_week[date_of_month == 25],
    baseline_births = mean(births[date_of_month %in% c(20:24, 27:30)]),
    .groups = "drop"
  ) |>
  mutate(pct_of_baseline = 100 * christmas_births / baseline_births)

christmas_data
#
#
#
summary(christmas_data)
#
#
#
ggplot(christmas_data, aes(x = year, y = pct_of_baseline)) +
  geom_line() +
  geom_point(aes(color = christmas_weekday)) +
  labs(x = "Year", y = "December 25 births (% of baseline)") +
  theme_minimal()
#
#
#
births_model <- lm(births ~ year + month + day_of_week, data = births_tibble)
summary(births_model)$r.squared
#
#
#
births_adjusted <- births_tibble |>
  mutate(pct_resid = 100 * residuals(births_model) / mean(births))

str(births_adjusted)
#
#
#
calendar_resid <- births_adjusted |>
  filter(!(month == 2 & date_of_month == 29)) |>
  group_by(month, date_of_month) |>
  summarise(pct_resid = mean(pct_resid), .groups = "drop") |>
  mutate(date = make_date(2001, month, date_of_month))

calendar_resid
#
#
#
#
