# Packages and file paths ----

library(tidyverse)
library(fredr)
library(openxlsx)
library(lubridate)
library(xts)
library(blsR)

# Set the FRED API Key, if a new user is using this you will have to obtain an API key from here: https://fred.stlouisfed.org/docs/api/api_key.html
fredr_set_key(key = 'c1f7f3d38687246c6d6e5b83898af5a1')

earliest_month_for_data_needs <- '2014-01-01' # Change this to a different value if needing data further back than 2000!
latest_month_for_data_needs <- '2024-08-01'  # Change this to the first day of the month for the month you would like to read data in through!

# Reading in data / preliminary cleaning ----

weights <- read.xlsx('input-price-index-relative-importance-table.xlsx', sheet = 'Weights')
weights <- weights %>%
  mutate(code = str_remove(code, pattern = 'PPI-')) %>%
  mutate(code = str_remove(code, pattern = 'MPI-'))

ppi_weights <- weights %>%
  filter(ppi_or_mpi == 'PPI')
mpi_weights <- weights %>%
  filter(ppi_or_mpi == 'MPI') 

rm(weights)

ppi_weights$code <- paste0('WPU', ppi_weights$code)

ppi_weights <- ppi_weights %>%
  mutate(code = case_when(
    code == 'WPU107107' ~ 'PCU3323213323219',
    code == 'WPU114406' ~ 'PCU3339223339229',
    code == 'WPU114815' ~ 'PCU3334153334155',
    TRUE ~ code
  ))
get_fred_data <- function(variables) {
  
  # Create an empty list to store the data frames
  dataframes_list <- list()
  
  # For each variable stored in ARTSvariables
  for (i in 1:length(variables)) {
    # Fetch the variable's time series using the fred API
    ## All data fetched will be monthly (frequency = 'm')
    data <- fredr(series_id = c(variables[i]), sort_order = 'asc', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = as.Date(latest_month_for_data_needs)) %>%
      # Select the date and value
      select(date, value)
    print(variables[i])
    # Store the title of the variable in 'col_name' (Ex. 'FurnitureStores')
    col_name <- variables[i]
    
    # Store the variable's data in dataframes_list, naming the dataframe by 'col_name' (i.e. the title of the variable)
    dataframes_list[[col_name]] <- data
  }
  
  # Return the list of data frames
  return(dataframes_list)
}
clean_fred_data <- function(data) {
  data <- data %>%
    # Rename the first column to 'Date'
    rename(date = colnames(.)[1]) %>%
    # Select Date and columns that end with '.value' 
    select(1, ends_with('.value')) %>%
    # Rename columns by dropping '.value' from all column names that end with '.value'
    rename_with(~gsub(".value", "", .), ends_with('.value')) %>%
    # Coerce 'Date' to a year-based date variable
    mutate(date = as.yearmon(date)) 
}
# Reading in PPI data ----

# Read in relevant PPI variables:

ppi_codes <- ppi_weights$code
dataframes_list <- get_fred_data(ppi_codes)

# Combine all data frames into a single data frame
ppi_data <- do.call(cbind, dataframes_list)
# Select only the value columns along with a date column
ppi_data <- clean_fred_data(ppi_data)

# Finalize PPI data ----

ppi_data <- ppi_data %>%
  pivot_longer(names_to = 'code', values_to = 'ppi_value', cols = -c('date'))

ppi_weights <- ppi_weights %>%
  select(code, adjusted_weight)

ppi_data <- ppi_data %>%
  left_join(ppi_weights, by = 'code')

# Reading in MPI data ----

# Crating monthly/quarterly/annual files ----

ppi_data_monthly <- ppi_data

ppi_data_quarterly <- as.xts(ppi_data) %>%
  apply.quarterly(FUN = colMeans) %>%
  as.data.frame() %>%
  rownames_to_column('Date') %>%
  mutate(Date = as.yearqtr(as.yearmon(Date)))

ppi_data_annual <- as.xts(ppi_data) %>%
  apply.yearly(FUN = colMeans) %>%
  as.data.frame() %>%
  rownames_to_column('Date') %>%
  mutate(Date = year(as.yearmon(Date)))

ppi_variables <- ppi_variables %>%
  rename('Variable' = 'title',
         'FRED ID' = 'id') %>%
  select(Variable, 'FRED ID')

# Output data ----

dataset_list <- list('Variables' = ppi_variables,
                     'Monthly' = ppi_data_monthly,
                     'Quarterly' = ppi_data_quarterly,
                     'Annual' = ppi_data_annual)

write.xlsx(dataset_list, "data-output/ppi_data_2000_through_current.xlsx")
