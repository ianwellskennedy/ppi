# Packages ----

# Set the package names to read in
packages <- c("tidyverse", "fredr", "openxlsx", "lubridate", "xts")

# Install packages that are not yet installed
installed_packages <- packages %in% rownames(installed.packages())

if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# Load the packages
invisible(lapply(packages, library, character.only = TRUE))

# Remove unneeded variables
rm(packages, installed_packages)

# File paths and environment variables ----

# Set the FRED API Key, if a new user is using this you will have to obtain an API key from here: https://fred.stlouisfed.org/docs/api/api_key.html
fredr_set_key(key = 'cbebc48b543b6420b4aa3ff9bd7a9878')

earliest_month_for_data_needs <- '2000-01-01' # Change this to a different value if needing data further back than 2000!
latest_month_for_data_needs <- '2025-06-01'  # Change this to the first day of the month for the month you would like to read data in through!

output_file_path <- "data-output/ppi_data_2000_through_current.xlsx"

# Custom functions ----

get_fred_data <- function(variables) {
  
  # Create an empty list to store the data frames
  dataframes_list <- list()
  
  # For each variable stored in variables
  for (i in 1:length(variables$id)) {
    # Fetch the variable's time series using the fred API
    ## All data fetched will be monthly (frequency = 'm')
    data <- fredr(series_id = c(variables$id[i]), sort_order = 'asc', frequency = 'm', observation_start = as.Date(earliest_month_for_data_needs), observation_end = as.Date(latest_month_for_data_needs)) %>%
      # Select the date and value
      select(date, value)
    
    # Store the title of the variable in 'col_name'
    col_name <- variables$title[i]
    
    # Store the variable's data in dataframes_list, naming the dataframe by 'col_name' (i.e. the title of the variable)
    dataframes_list[[col_name]] <- data
  }
  
  # Return the list of data frames
  return(dataframes_list)
}
clean_fred_data <- function(data) {
  data <- data %>%
    # Rename the first column to 'Date'
    rename(Date = colnames(.)[1]) %>%
    # Select Date and columns that end with '.value' 
    select(1, ends_with('.value')) %>%
    # Rename columns by dropping '.value' from all column names that end with '.value'
    rename_with(~gsub(".value", "", .), ends_with('.value')) %>%
    # Coerce 'Date' to a year-based date variable
    mutate(Date = as.yearmon(Date)) 
}

# Establishing a list of variables (i.e. PPIs) ----

# Read in relevant PPI variables:
ppi_variables <- fredr_series_search_text('Producer Price Index by Commodity') %>%
  filter(seasonal_adjustment == 'Not Seasonally Adjusted' & frequency == 'Monthly' & as.Date(observation_end) >= latest_month_for_data_needs & as.Date(observation_start) <= earliest_month_for_data_needs) %>%
  distinct(title, .keep_all = T) %>%
  select(id, title) %>%
  arrange(title) %>%
  mutate(title_short = str_remove(title, pattern = "Producer Price Index by Commodity: "))

write.xlsx(ppi_variables, 'data-output/ppi_variables.xlsx')

# Reading in data ----

dataframes_list <- get_fred_data(ppi_variables)
# Combine all data frames into a single data frame
ppi_data <- do.call(cbind, dataframes_list)
# Select only the value columns along with a date column
ppi_data <- clean_fred_data(ppi_data)

# Creating monthly, quarterly, and annual files ----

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

write.xlsx(dataset_list, output_file_path)
