# Builds the emissions estimates behind the page.
#
#   Rscript data/build_data.R      (run from the project root)
#
# Inputs
#   data/acs_2022.csv                      median income, population, households by ZIP (ACS 5-year, 2022)
#   data/cu-income-before-taxes-2022.xlsx  BLS Consumer Expenditure Survey, Table 1203
#   data/bls_categories.csv                which BLS rows go into each category
#   data/zips.geojson                      ZIP boundaries (Census ZCTAs, 2020)
#   data/outline.geojson                   outer edge of the nine ZIPs combined, for the first illustration
# Outputs
#   data/emissions_by_zip.csv
#   data.js                                everything the page draws
#
# Method, for each ZIP:
#   1. Median household income picks a BLS income bracket.
#   2. Average dollars spent per household in that bracket, by category,
#      times kg CO2e per dollar, gives emissions per household.
#   3. Times households, divided by population, gives emissions per person.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(jsonlite)
})

# kg CO2e per dollar spent (CoolClimate Network, Center for Sustainable Systems)
intensity <- c(Transportation = 0.55, Food = 0.45, Goods = 0.40, Housing = 0.30, Services = 0.20)

# BLS Table 1203: each item is a title row followed by Mean / Share / SE / CV rows ------------
brackets <- c("All households", "Less than $15,000", "$15,000 to $29,999", "$30,000 to $39,999",
              "$40,000 to $49,999", "$50,000 to $69,999", "$70,000 to $99,999",
              "$100,000 to $149,999", "$150,000 to $199,999", "$200,000 and more")
lower <- c(0, 15000, 30000, 40000, 50000, 70000, 100000, 150000, 200000)

raw <- suppressMessages(read_excel("data/cu-income-before-taxes-2022.xlsx", col_names = FALSE, col_types = "text"))
label <- trimws(raw[[1]])
bls_mean <- function(item) {
  start <- which(label == item)[1]
  if (is.na(start)) stop("Not in the BLS table: ", item)
  row <- start + which(label[(start + 1):(start + 6)] == "Mean")[1]
  setNames(suppressWarnings(as.numeric(unlist(raw[row, 2:11]))), brackets)
}

items <- read.csv("data/bls_categories.csv", stringsAsFactors = FALSE)
spending <- bind_rows(lapply(seq_len(nrow(items)), function(i) {
  tibble(category = items$category[i], item = items$item[i],
         bracket = brackets, dollars = bls_mean(items$bls_row[i]))
}))

by_category <- spending %>%
  group_by(bracket, category) %>%
  summarise(dollars = sum(dollars), .groups = "drop") %>%
  mutate(kg_household = dollars * intensity[category])

# ZIPs ---------------------------------------------------------------------------------------
zips <- read.csv("data/acs_2022.csv", colClasses = c(zip = "character")) %>%
  mutate(bracket = brackets[-1][findInterval(median_household_income, lower)])

emissions <- zips %>%
  left_join(by_category, by = "bracket", relationship = "many-to-many") %>%
  mutate(kg_total = kg_household * households, kg_pc = kg_total / population)
stopifnot(!anyNA(emissions$kg_total))

by_zip <- emissions %>%
  group_by(zip, median_household_income, population, households, bracket) %>%
  summarise(kg_total = sum(kg_total), .groups = "drop") %>%
  mutate(kg_pc = kg_total / population)

write.csv(
  emissions %>% select(zip, bracket, category, dollars, kg_household, kg_total, kg_pc),
  "data/emissions_by_zip.csv", row.names = FALSE)

# Citywide shares, next to the same calculation for the average U.S. household ----------------
us <- by_category %>% filter(bracket == "All households") %>%
  transmute(category, us_share = kg_household / sum(kg_household) * 100)

shares <- emissions %>%
  group_by(category) %>%
  summarise(kg_total = sum(kg_total), .groups = "drop") %>%
  mutate(share = kg_total / sum(kg_total) * 100, kg_pc = kg_total / sum(zips$population)) %>%
  left_join(us, by = "category") %>%
  arrange(desc(share))

# Citywide emissions per person for each item, for the receipt
item_pc <- zips %>%
  left_join(spending, by = "bracket", relationship = "many-to-many") %>%
  mutate(kg = dollars * intensity[category] * households) %>%
  group_by(category, item) %>%
  summarise(kgPc = sum(kg) / sum(zips$population), .groups = "drop") %>%
  arrange(desc(kgPc))
stopifnot(!anyNA(item_pc$kgPc))

city_pc <- sum(by_zip$kg_total) / sum(by_zip$population)

out <- list(
  cityPerCapita = city_pc,
  items = item_pc,
  brackets = brackets[-1],
  intensity = as.list(intensity),
  shares = shares %>% select(category, share, usShare = us_share, kgPc = kg_pc),
  zips = lapply(by_zip$zip, function(z) {
    r <- by_zip[by_zip$zip == z, ]
    e <- emissions[emissions$zip == z, ]
    list(zip = z, income = r$median_household_income, population = r$population,
         households = r$households, bracket = r$bracket, kgPc = r$kg_pc,
         byCategory = as.list(setNames(e$kg_pc, e$category)),
         dollars = as.list(setNames(e$dollars, e$category)))
  }),
  geo = read_json("data/zips.geojson"),
  outline = read_json("data/outline.geojson")
)
writeLines(paste0("window.CBEI = ", toJSON(out, auto_unbox = TRUE, digits = 6), ";"), "data.js")

print(as.data.frame(shares %>% select(-kg_total)), digits = 3)
print(as.data.frame(by_zip %>% arrange(kg_pc)), digits = 5)
cat("Berkeley per person:", round(city_pc), "kg\n")
