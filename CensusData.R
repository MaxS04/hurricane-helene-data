library(tidycensus)
library(here)
library(tidyverse)
library(sf)
library(units)
#library(tidyr)



# Getting census data ------------

# Tutorial to work with census data at: https://www.youtube.com/watch?v=1WKAeM8yR-0&t=3s
# Request API key at: https://api.census.gov/data/key_signup.html

api_key <- 'b3b4a0116be055b9ff20c0aa253e8aaaeffa2ebf' ## Add your API key here
census_api_key(api_key, install = TRUE, overwrite=TRUE)

#define year
year <- 2024

#define target states
target_states <- c("NC", "SC", "TN", "VA", "GA")

# Defining sociodemographic variable to explore: total population ------
variable <- "B01001_001"  # Total Population (POP)

#Map attributes to the 5-year data profile variables
acs_vars <- c(
  # Demographics (DP05)
  female_pct          = "DP05_0003P",
  median_age          = "DP05_0018",
  hispanic_pct        = "DP05_0071P",
  black_pct           = "DP05_0038P",
  native_amer_pct     = "DP05_0039P",
  asian_pct           = "DP05_0044P",
  under_5_pct         = "DP05_0005P", # For age dependency
  over_65_pct         = "DP05_0024P", # For age dependency
  
  # Social / Household (DP02)
  english_second_pct  = "DP02_0112P",
  kids_married_pct    = "DP02_0014P",
  female_head_hh_pct  = "DP02_0011P",
  married_fam_pct     = "DP02_0002P",
  disability_pct      = "DP02_0072P",
  less_than_grade9    = "DP02_0059P", # For < Grade 12 calculation
  grade9_to_12        = "DP02_0060P", # For < Grade 12 calculation
  
  # Economic / Employment (DP03)
  unemployment_pct    = "DP03_0009P",
  female_employ_pct   = "DP03_0011P",
  per_capita_income   = "DP03_0088",
  income_over_200k    = "DP03_0061P",
  social_security_pct = "DP03_0066P",
  poverty_pct         = "DP03_0128P",
  no_insurance_pct    = "DP03_0099P",
  service_sector_pct  = "DP03_0028P",
  extractive_pct      = "DP03_0033P",
  
  # Housing / Transport (DP04)
  median_rent         = "DP04_0134",
  median_home_val     = "DP04_0089",
  vacant_housing_pct  = "DP04_0003P",
  renter_occupied_pct = "DP04_0047P",
  no_auto_pct         = "DP04_0058P",
  mobile_homes_pct    = "DP04_0014P",
  hh_size_owner       = "DP04_0048",   # for average household size
  hh_size_renter      = "DP04_0049",   # for average household size
  housing_cost_owner  = "DP04_0115P", # Owner spending >35% income 
  housing_cost_renter = "DP04_0142P"  # Renter spending >35% income
)

# Getting total population data for the selected states ----
pop.raw <- get_acs(
  geography = "county", 
  variables = variable, 
  year = year, 
  state = c("NC","TN","VA","SC","GA"),
  geometry = TRUE,
  key = api_key,
  survey = "acs5", 
  output = "wide"
)

pop.total <- pop.raw %>% 
  mutate(
    geoid = GEOID,
    name = NAME,
    pop_total = B01001_001E,
    geometry = geometry,
    .keep = "none"
  )

pop.total <- pop.total %>% 
  separate(name, #separating information about county and state in two different columns
           sep = ",",
           into = c("county", "state"), 
           remove = FALSE) %>% 
  mutate(county = str_remove(county," County")) #removing the word "County" after their names

saveRDS(pop.total, here("Outputs", "pop_total.rds"))


# Calculate area in square meters, convert to sq miles, and estimate population density
pop.density <- pop.total %>%
  mutate(
    # st_area returns area in square meters
    area_sq_meters = st_area(geometry),
    # Convert to square miles
    area_sq_miles = set_units(area_sq_meters, "mi2"),
    # Calculate population density (people / sq. mile)
    pop_density = pop_total/as.numeric(area_sq_miles)
  )

saveRDS(pop.density, here("Outputs", "pop_density.rds"))


# Creating counties dataset
counties <- pop.total %>% 
  select(-pop_total)

saveRDS(counties, here("Outputs", "counties.rds"))


# Creating state boundary polygons
states <- pop.total %>% 
  group_by(state) %>% 
  summarise(geometry = st_union(geometry))

saveRDS(states, here("Outputs", "states.rds"))

# Get Remaining variables' data
fetch_acs_data <- function(geo_level) {
  # Get raw data wide format across all target states
  raw_data <- get_acs(
    geography = geo_level,
    variables = acs_vars,
    state = target_states,
    geometry = TRUE,      # Save geometry
    year = 2024,          # Switch to desired year if needed
    survey = "acs5",      # Using 5-year estimate to capture rural counties
    output = "wide"
  )
  
  # Clean and caluculate compound variables 
  processed_data <- raw_data %>%
    mutate(
      age_dependency_pct = under_5_pctE + over_65_pctE,
      completed_less_grade12_pct = less_than_grade9E + grade9_to_12E,
      avg_persons_per_hh = (hh_size_ownerE + hh_size_renterE) / 2,
      housing_cost_burden_proxy_pct = (housing_cost_ownerE + housing_cost_renterE) / 2
    ) %>%
    select(
      GEOID, NAME,
      female_population_pct = female_pctE,
      median_age = median_ageE,
      hispanic_population_pct = hispanic_pctE,
      african_american_population_pct = black_pctE,
      native_american_population_pct = native_amer_pctE,
      asian_population_pct = asian_pctE,
      age_dependency_pct,
      english_as_second_lang_pct = english_second_pctE,
      children_in_married_families_pct = kids_married_pctE,
      female_headed_households_pct = female_head_hh_pctE,
      married_families_pct = married_fam_pctE,
      population_with_disability_pct = disability_pctE,
      adults_completed_less_than_grade12_pct = completed_less_grade12_pct,
      unemployment_pct = unemployment_pctE,
      female_employment_pct = female_employ_pctE,
      per_capita_income = per_capita_incomeE,
      annual_income_over_200k_pct = income_over_200kE,
      social_security_income_pct = social_security_pctE,
      poverty_pct = poverty_pctE,
      population_without_health_insurance_pct = no_insurance_pctE,
      service_sector_employment_pct = service_sector_pctE,
      extractive_sector_employment_pct = extractive_pctE,
      median_rent = median_rentE,
      median_home_value = median_home_valE,
      vacant_housing_pct = vacant_housing_pctE,
      renter_occupied_housing_pct = renter_occupied_pctE,
      no_automobile_pct = no_auto_pctE,
      mobile_homes_pct = mobile_homes_pctE,
      persons_per_housing_unit = avg_persons_per_hh,
      housing_burden_over_35_pct = housing_cost_burden_proxy_pct
    )
  
  return(processed_data)
}

# Execute and save to .rds files
state_level_data  <- fetch_acs_data("state")
county_level_data <- fetch_acs_data("county")

saveRDS(state_level_data, here("Outputs", "states_demographics.rds"))
saveRDS(county_level_data, here("Outputs", "counties_demographics.rds"))



