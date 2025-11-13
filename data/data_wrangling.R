library(tidyverse)
library(readxl)
library(janitor)
library(reshape2)
library(tigris)
library(viridis)
library(statebins)
library(raster)
library(maps)



spi <- read_excel("data/unprocessed/us-social-progress-index-results-public-4.xlsx") %>% 
  rename(state = State)

deaths <- read_excel("data/unprocessed/deaths_fixed.xlsx")

vaccine <- read_csv("data/unprocessed/us-covid-share-fully-vaccinated.csv") %>%
  filter(Day == "5/16/2021") 

income <- read_excel("data/unprocessed/income_data_fixed.xlsx") 

unemployment <- read_excel("data/unprocessed/unemployment_data.xlsx")

race_ethnicity <- read_excel("data/unprocessed/race_ethnicity_data.xlsx") %>% 
  dplyr::select(-c(native_hawaii_other_pac_i))

poverty <- read_excel("data/unprocessed/poverty_data.xlsx")


join_1 <- left_join(spi, vaccine, by = c("state" = "Entity"))

join_2 <- left_join(join_1, income, by = "state")

join_3 <- left_join(join_2, unemployment, by = "state")

join_4 <- left_join(join_3, race_ethnicity, by = "state")

join_5 <- left_join(join_4, poverty, by = "state")

spi_dat <- left_join(join_5, deaths, by = "state")


write_rds(file = "data/processed/spi_dat_test.rds", spi_dat)







spi_1 <- read_excel("data/unprocessed/us-social-progress-index-results-public-4.xlsx") %>%
  rename("state" = "State")

deaths_1 <- read_excel("data/unprocessed/deaths_fixed.xlsx")

vaccine_1 <- read_csv("data/unprocessed/us-covid-share-fully-vaccinated.csv") %>%
  filter(Day == "5/16/2021") %>%
clean_names() %>%
dplyr::select(c(entity, percentage_of_population_that_is_fully_vaccinated))

income_1 <- read_excel("data/unprocessed/income_data_fixed.xlsx") %>% 
clean_names()

unemployment_1 <- read_excel("data/unprocessed/unemployment_data.xlsx") %>% 
clean_names()

race_ethnicity_1 <- read_excel("data/unprocessed/race_ethnicity_data.xlsx") %>% 
  clean_names() %>%
  dplyr::select(-c(native_hawaii_other_pac_i))

poverty_1 <- read_excel("data/unprocessed/poverty_data.xlsx")


join_1_1 <- left_join(spi_1, vaccine_1, by = c("state" = "entity"))

join_2_1 <- left_join(join_1_1, income_1, by = "state")

join_3_1 <- left_join(join_2_1, unemployment_1, by = "state")

join_4_1 <- left_join(join_3_1, race_ethnicity_1, by = "state")

join_5_1 <- left_join(join_4_1, poverty_1, by = "state")

spi_dat_1 <- left_join(join_5_1, deaths_1, by = "state")

spi_dat_1 <- spi_dat_1 %>%
  rename("people_fully_vaccinated_per_hundred" = "percentage_of_population_that_is_fully_vaccinated",
         "median_income" = "median_household_income",
         "unemploy_rate" = "unemployment_rate",
         "white" = "percentage_of_the_population_that_is_white",
         "black" = "percentage_of_the_population_that_is_black",
         "hispanic" = "percentage_of_the_population_that_is_hispanic",
         "asian" = "percentage_of_the_population_that_is_asian",
         "multiracial" = "percentage_of_the_population_that_is_multiracial",
         "native_amer_or_alaskan" = "percentage_of_the_population_that_is_native_american_or_native_alaskan",
         "deaths_per_100k" = "COVID-19 Deaths Per 100,000 People",
         "poverty_rate" = "Poverty Rate")


write_rds(file = "data/processed/spi_dat_test_1.rds", spi_dat_1)
