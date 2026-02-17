library(tidyverse)
tuesdata <- tidytuesdayR::tt_load(2025, week = 26)

gas <- tuesdata$weekly_gas_prices
gas
gas %>%
  mutate(date = as.Date(date))

write_csv(x = gas, file = "data/gas.csv")

