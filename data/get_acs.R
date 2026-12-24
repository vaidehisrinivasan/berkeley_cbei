# Pulls income, population, and households for the nine ZIP codes and writes data/acs_2022.csv.
# Needs a Census API key: tidycensus::census_api_key("YOUR_KEY")
library(tidycensus)
library(dplyr)

zips <- c("94702", "94703", "94704", "94705", "94706", "94707", "94708", "94709", "94710")

get_acs(
  geography = "zcta", year = 2022, survey = "acs5", output = "wide",
  variables = c(median_household_income = "B19013_001", population = "B01003_001", households = "B11001_001")
) %>%
  filter(GEOID %in% zips) %>%
  select(zip = GEOID, median_household_income = median_household_incomeE, population = populationE, households = householdsE) %>%
  arrange(zip) %>%
  write.csv("data/acs_2022.csv", row.names = FALSE, quote = FALSE)
