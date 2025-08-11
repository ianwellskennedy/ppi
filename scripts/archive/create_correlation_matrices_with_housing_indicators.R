# Packages ----
library(tidyverse)
library(fredr)
library(openxlsx)
library(lubridate)
library(xts)
library(blsR)

# Reading in cpi data ----

# Set the FRED API Key, if a new user is using this you will have to obtain an API key from here: https://fred.stlouisfed.org/docs/api/api_key.html
fredr_set_key(key = 'c1f7f3d38687246c6d6e5b83898af5a1')

earliest_month_for_data_needs <- '2000-01-01' #Change this to a different value if needing data further back than 2000!

# Consumer Price Index for All Urban Consumers: All Items Less Food and Energy in U.S. City Average: 'CPILFESL'
inflation <- fredr(series_id = 'CPILFESL', frequency = 'm', observation_start = as.Date('2000-01-01'), observation_end = Sys.Date()) %>%
  select(date, value)

inflation <- inflation %>%
  mutate(date = as.yearmon(date))

cpi_current <- inflation %>%
  filter(date == 'Mar 2024') %>%
  select(value)

cpi_current <- cpi_current$value
inflation <- inflation %>%
  mutate(value = cpi_current/value) %>%
  rename(Date = date, Rate = value)

# Read in/clean ppi data ----
ppi_data <- read.xlsx("data-output/ppi_data_2000_through_current.xlsx",
                      sheet = 'Monthly') %>%
  mutate(Date = as.yearmon(Date))

ppi_data <- ppi_data %>%
  left_join(inflation, by = 'Date')

ppi_data <- ppi_data %>%
  mutate(across(c(ProducerPriceIndexbyCommodityAllCommodities:ProducerPriceIndexbyCommodityMetalsandMetalProductsOtherAlloySteelCastings_ExceptInvestment), ~ . * Rate)) %>%
  select(-Rate) %>%
  filter(Date <= 'Mar 2024')

# Read in/clean variables of interest ----
cost_of_building_and_buying_variables <- c('MSPNHSUS', #Median Sales Price for New Houses Sold in the United States
                                           'WPUIP23111013', #Producer Price Index by Commodity: Inputs to Industries: Net Inputs to Single Family Residential Construction, Goods Less Foods and Energy
                                           'WPUIP23112013' #Producer Price Index by Commodity: Inputs to Industries: Net Inputs to Multifamily Residential Construction, Goods Less Foods and Energy
)

median_sales_price_new_homes <- fredr(series_id = 'MSPNHSUS', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date(), aggregation_method = 'avg') %>%
  select(date, value) %>%
  rename(median_sales_price_new_homes = value)
ppi_inputs_to_sf_construction_less_food_energy <- fredr(series_id = 'WPUIP23111013', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date()) %>%
  select(date, value)%>%
  rename(ppi_inputs_to_sf_construction_less_food_energy = value)
ppi_inputs_to_mf_construction_less_food_energy <- fredr(series_id = 'WPUIP23112013', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date()) %>%
  select(date, value) %>%
  rename(ppi_inputs_to_mf_construction_less_food_energy = value)
mortgage_rates <-  fredr(series_id = 'MORTGAGE30US', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date(), aggregation_method = 'avg') %>%
  select(date, value) %>%
  rename(mortgage_rate = value)

housing_indicators <- median_sales_price_new_homes %>%
  left_join(mortgage_rates, by = 'date') %>%
  left_join(ppi_inputs_to_sf_construction_less_food_energy, by = 'date') %>%
  left_join(ppi_inputs_to_mf_construction_less_food_energy, by = 'date') %>%
  mutate(Date = as.yearmon(date)) %>%
  select(-date) %>%
  select(Date, everything())

rm(mortgage_rates, median_sales_price_new_homes, ppi_inputs_to_sf_construction_less_food_energy, ppi_inputs_to_mf_construction_less_food_energy, cpi_current, earliest_month_for_data_needs, cost_of_building_and_buying_variables)

housing_indicators <- housing_indicators %>%
  left_join(inflation, by = 'Date') %>%
  mutate(median_sales_price_new_homes = median_sales_price_new_homes * Rate,
         ppi_inputs_to_sf_construction_less_food_energy = ppi_inputs_to_sf_construction_less_food_energy * Rate,
         ppi_inputs_to_mf_construction_less_food_energy = ppi_inputs_to_mf_construction_less_food_energy * Rate) %>%
  select(-Rate)

# Generate YOY growth rates ----

ppi_data <- as.xts(ppi_data)
ppi_data <- ppi_data / lag(ppi_data, 12) - 1
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 2001')

housing_indicators <- as.xts(housing_indicators)
housing_indicators <- housing_indicators / lag(housing_indicators, 12) - 1
housing_indicators <- as.data.frame(housing_indicators) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 2001')

median_sales_price_new_homes <- housing_indicators %>%
  select(date, median_sales_price_new_homes)

mortgage_rates <- housing_indicators %>%
  select(date, mortgage_rate)

ppi_inputs_to_sf_mf_construction_less_food_energy <- housing_indicators %>%
  select(date, ppi_inputs_to_sf_construction_less_food_energy, ppi_inputs_to_mf_construction_less_food_energy) %>%
  filter(date >= 'Dec 2015')

rm(housing_indicators, inflation)

# No lag correlations ----

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

no_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 0)
no_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 0)


# 1 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

one_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 1)
one_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 1)

# 2 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

two_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 2)
two_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 2)

# 3 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

three_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 3)
three_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 3)


# 4 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

four_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 4)
four_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 4)


# 5 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

five_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 5)
five_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 5)


# 6 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

six_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 6)
six_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 6)


# 7 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

seven_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 7)
seven_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 7)


# 8 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

eight_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 8)
eight_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 8)



# 9 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

nine_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 9)
nine_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 9)



# 10 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ten_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 10)
ten_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 10)



# 11 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

eleven_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 11)
eleven_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 11)



# 12 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

median_sales_price_new_homes <- median_sales_price_new_homes[-1,]
mortgage_rates <- mortgage_rates[-1,]

median_sales_price_new_homes_correlations <- as.data.frame(cor(median_sales_price_new_homes$median_sales_price_new_homes, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
median_sales_price_new_homes_correlations <- median_sales_price_new_homes_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

mortgage_rate_correlations <- as.data.frame(cor(mortgage_rates$mortgage_rate, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
mortgage_rate_correlations <- mortgage_rate_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

twelve_month_lag_correlations_median_sales_price <- median_sales_price_new_homes_correlations %>%
  mutate(lag_months = 12)
twelve_month_lag_correlations_mortgage_rates <- mortgage_rate_correlations %>%
  mutate(lag_months = 12)










# The next portion re-reads in ppi/housing indicator data to run correlations on inputs to construction PPIs
# Reading in cpi data ----

# Set the FRED API Key, if a new user is using this you will have to obtain an API key from here: https://fred.stlouisfed.org/docs/api/api_key.html
fredr_set_key(key = 'c1f7f3d38687246c6d6e5b83898af5a1')

earliest_month_for_data_needs <- '2000-01-01' #Change this to a different value if needing data further back than 2000!

# Consumer Price Index for All Urban Consumers: All Items Less Food and Energy in U.S. City Average: 'CPILFESL'
inflation <- fredr(series_id = 'CPILFESL', frequency = 'm', observation_start = as.Date('2000-01-01'), observation_end = Sys.Date()) %>%
  select(date, value)

inflation <- inflation %>%
  mutate(date = as.yearmon(date))

cpi_current <- inflation %>%
  filter(date == 'Jan 2024') %>%
  select(value)

cpi_current <- cpi_current$value
inflation <- inflation %>%
  mutate(value = cpi_current/value) %>%
  rename(Date = date, Rate = value)

# Read in/clean ppi data ----
ppi_data <- read.xlsx("data-output/ppi_data_2000_through_current.xlsx",
                      sheet = 'Monthly') %>%
  mutate(Date = as.yearmon(Date))

ppi_data <- ppi_data %>%
  left_join(inflation, by = 'Date')

ppi_data <- ppi_data %>%
  mutate(across(c(ProducerPriceIndexbyCommodityAllCommodities:ProducerPriceIndexbyCommodityMetalsandMetalProductsOtherAlloySteelCastings_ExceptInvestment), ~ . * Rate)) %>%
  select(-Rate)

# Read in/clean variables of interest ----
cost_of_building_and_buying_variables <- c('MSPNHSUS', #Median Sales Price for New Houses Sold in the United States
                                           'WPUIP23111013', #Producer Price Index by Commodity: Inputs to Industries: Net Inputs to Single Family Residential Construction, Goods Less Foods and Energy
                                           'WPUIP23112013' #Producer Price Index by Commodity: Inputs to Industries: Net Inputs to Multifamily Residential Construction, Goods Less Foods and Energy
)

median_sales_price_new_homes <- fredr(series_id = 'MSPNHSUS', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date(), aggregation_method = 'avg') %>%
  select(date, value) %>%
  rename(median_sales_price_new_homes = value)
ppi_inputs_to_sf_construction_less_food_energy <- fredr(series_id = 'WPUIP23111013', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date()) %>%
  select(date, value)%>%
  rename(ppi_inputs_to_sf_construction_less_food_energy = value)
ppi_inputs_to_mf_construction_less_food_energy <- fredr(series_id = 'WPUIP23112013', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date()) %>%
  select(date, value) %>%
  rename(ppi_inputs_to_mf_construction_less_food_energy = value)
mortgage_rates <-  fredr(series_id = 'MORTGAGE30US', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = Sys.Date(), aggregation_method = 'avg') %>%
  select(date, value) %>%
  rename(mortgage_rate = value)

housing_indicators <- median_sales_price_new_homes %>%
  left_join(mortgage_rates, by = 'date') %>%
  left_join(ppi_inputs_to_sf_construction_less_food_energy, by = 'date') %>%
  left_join(ppi_inputs_to_mf_construction_less_food_energy, by = 'date') %>%
  mutate(Date = as.yearmon(date)) %>%
  select(-date) %>%
  select(Date, everything())

rm(mortgage_rates, median_sales_price_new_homes, ppi_inputs_to_sf_construction_less_food_energy, ppi_inputs_to_mf_construction_less_food_energy, cpi_current, earliest_month_for_data_needs, cost_of_building_and_buying_variables)

housing_indicators <- housing_indicators %>%
  left_join(inflation, by = 'Date') %>%
  mutate(median_sales_price_new_homes = median_sales_price_new_homes * Rate,
         ppi_inputs_to_sf_construction_less_food_energy = ppi_inputs_to_sf_construction_less_food_energy * Rate,
         ppi_inputs_to_mf_construction_less_food_energy = ppi_inputs_to_mf_construction_less_food_energy * Rate) %>%
  select(-Rate)

# Generate YOY growth rates ----

ppi_data <- as.xts(ppi_data)
ppi_data <- ppi_data / lag(ppi_data, 12) - 1
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 2001')

housing_indicators <- as.xts(housing_indicators)
housing_indicators <- housing_indicators / lag(housing_indicators, 12) - 1
housing_indicators <- as.data.frame(housing_indicators) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 2001')

median_sales_price_new_homes <- housing_indicators %>%
  select(date, median_sales_price_new_homes)

mortgage_rates <- housing_indicators %>%
  select(date, mortgage_rate)

ppi_inputs_to_sf_mf_construction_less_food_energy <- housing_indicators %>%
  select(date, ppi_inputs_to_sf_construction_less_food_energy, ppi_inputs_to_mf_construction_less_food_energy) %>%
  filter(date >= 'Dec 2015')

ppi_data <- ppi_data %>%
  filter(date >= 'Dec 2015')
rm(housing_indicators, inflation)



# No lag correlations ----

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

no_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 0)
no_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 0)


# 1 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

one_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 1)
one_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 1)


# 2 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

two_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 2)
two_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 2)

# 3 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

three_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 3)
three_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 3)

# 4 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

four_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 4)
four_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 4)


# 5 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

five_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 5)
five_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 5)


# 6 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

six_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 6)
six_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 6)

# 7 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

seven_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 7)
seven_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 7)


# 8 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

eight_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 8)
eight_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 8)


# 9 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

nine_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 9)
nine_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 9)



# 10 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ten_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 10)
ten_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 10)



# 11 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

eleven_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 11)
eleven_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 11)



# 12 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

ppi_inputs_to_sf_mf_construction_less_food_energy <- ppi_inputs_to_sf_mf_construction_less_food_energy[-1,]

ppi_inputs_to_sf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_sf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_sf_construction_correlations <- ppi_inputs_to_sf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

ppi_inputs_to_mf_construction_correlations <- as.data.frame(cor(ppi_inputs_to_sf_mf_construction_less_food_energy$ppi_inputs_to_mf_construction_less_food_energy, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
ppi_inputs_to_mf_construction_correlations <- ppi_inputs_to_mf_construction_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

twelve_month_lag_correlations_inputs_to_sf_construction <- ppi_inputs_to_sf_construction_correlations %>%
  mutate(lag_months = 12)
twelve_month_lag_correlations_inputs_to_mf_construction <- ppi_inputs_to_mf_construction_correlations %>%
  mutate(lag_months = 12)


# output correlations ----
median_sales_price_new_homes_correlations <- no_lag_correlations_median_sales_price %>%
  rbind(one_month_lag_correlations_median_sales_price) %>%
  rbind(two_month_lag_correlations_median_sales_price) %>%
  rbind(three_month_lag_correlations_median_sales_price) %>%
  rbind(four_month_lag_correlations_median_sales_price) %>%
  rbind(five_month_lag_correlations_median_sales_price) %>%
  rbind(six_month_lag_correlations_median_sales_price) %>%
  rbind(seven_month_lag_correlations_median_sales_price) %>%
  rbind(eight_month_lag_correlations_median_sales_price) %>%
  rbind(nine_month_lag_correlations_median_sales_price) %>%
  rbind(ten_month_lag_correlations_median_sales_price) %>%
  rbind(eleven_month_lag_correlations_median_sales_price) %>%
  rbind(twelve_month_lag_correlations_median_sales_price) %>%
  arrange(name, lag_months) %>%
  rename(median_sales_price_of_new_homes_cor = value)

mortgage_rate_correlations <- no_lag_correlations_mortgage_rates %>%
  rbind(one_month_lag_correlations_mortgage_rates) %>%
  rbind(two_month_lag_correlations_mortgage_rates) %>%
  rbind(three_month_lag_correlations_mortgage_rates) %>%
  rbind(four_month_lag_correlations_mortgage_rates) %>%
  rbind(five_month_lag_correlations_mortgage_rates) %>%
  rbind(six_month_lag_correlations_mortgage_rates) %>%
  rbind(seven_month_lag_correlations_mortgage_rates) %>%
  rbind(eight_month_lag_correlations_mortgage_rates) %>%
  rbind(nine_month_lag_correlations_mortgage_rates) %>%
  rbind(ten_month_lag_correlations_mortgage_rates) %>%
  rbind(eleven_month_lag_correlations_mortgage_rates) %>%
  rbind(twelve_month_lag_correlations_mortgage_rates) %>%
  arrange(name, lag_months) %>%
  rename(mortgage_rate_cor = value)

inputs_to_sf_construction_less_food_and_energy_correlations <- no_lag_correlations_inputs_to_sf_construction %>%
  rbind(one_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(two_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(three_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(four_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(five_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(six_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(seven_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(eight_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(nine_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(ten_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(eleven_month_lag_correlations_inputs_to_sf_construction) %>%
  rbind(twelve_month_lag_correlations_inputs_to_sf_construction) %>%
  arrange(name, lag_months) %>%
  rename(ppi_inputs_to_sf_constr_less_food_and_energy_cor = value)

inputs_to_mf_construction_less_food_and_energy_correlations <- no_lag_correlations_inputs_to_mf_construction %>%
  rbind(one_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(two_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(three_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(four_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(five_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(six_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(seven_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(eight_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(nine_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(ten_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(eleven_month_lag_correlations_inputs_to_mf_construction) %>%
  rbind(twelve_month_lag_correlations_inputs_to_mf_construction) %>%
  arrange(name, lag_months) %>%
  rename(ppi_inputs_to_mf_constr_less_food_and_energy_cor = value)

all_correlations <- median_sales_price_new_homes_correlations %>%
  left_join(mortgage_rate_correlations, by = c('name', 'lag_months')) %>%
 # left_join(inputs_to_sf_construction_less_food_and_energy_correlations, by = c('name', 'lag_months')) %>%
 # left_join(inputs_to_mf_construction_less_food_and_energy_correlations, by = c('name', 'lag_months')) %>%
  select(name, lag_months, everything()) %>%
  rename(ppi = name)

write.xlsx(all_correlations, "data-output/housing_indicators_correlations_with_relevant_ppis.xlsx")

