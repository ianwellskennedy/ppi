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
inflation <- fredr(series_id = 'CPILFESL', frequency = 'm', observation_start = as.Date('2000-01-01'), observation_end = Sys.Date(), units = 'pc1') %>%
  mutate(cpi = value/100) %>%
  select(date, cpi) %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 20')
  

# Read in/clean ppi data ----
ppi_data <- read.xlsx("data-output/ppi_data_2000_through_current.xlsx",
                      sheet = 'Monthly') %>%
  mutate(Date = as.yearmon(Date))

ppi_data <- as.xts(ppi_data)
ppi_data <- ppi_data / lag(ppi_data, 12) - 1
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date)) %>%
  filter(date >= 'Jan 2017')


# No lag correlations ----

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))

no_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 0)

# 1 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


one_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 1)

# 2 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


two_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 2)

# 3 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


three_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 3)


# 4 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


four_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 4)

# 5 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


five_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 5)

# 6 month lag correlations ----
ppi_data <- as.xts(ppi_data)
ppi_data <- lag(ppi_data, 1)
ppi_data <- as.data.frame(ppi_data) %>%
  rownames_to_column('date') %>%
  mutate(date = as.yearmon(date))
ppi_data <- ppi_data[-1,]

inflation <- inflation[-1,]

cpi_correlations <- as.data.frame(cor(inflation$cpi, ppi_data[, c(2:ncol(ppi_data))], use = "complete.obs"))
cpi_correlations <- cpi_correlations %>%
  pivot_longer(cols = c(1:ncol(ppi_data)-1))


six_month_lag_correlations_cpi <- cpi_correlations %>%
  mutate(lag_months = 6)

cpi_correlations <- no_lag_correlations_cpi %>%
  rbind(one_month_lag_correlations_cpi) %>%
  rbind(two_month_lag_correlations_cpi) %>%
  rbind(three_month_lag_correlations_cpi) %>%
  rbind(four_month_lag_correlations_cpi) %>%
  rbind(five_month_lag_correlations_cpi) %>%
  rbind(six_month_lag_correlations_cpi) %>%
  arrange(name, lag_months) 
