# ---------------------------------------------------- #
# deportation-data-build.R # 
# ---------------------------------------------------- #

# this file takes the raw data to build the main 
# analytic file



# ----
# libraries and data import

library( arrow )     # for working with .parquet files
library( dplyr )     # data manipulation
library( tidyr )     # data manipulation
library( lubridate ) # working with dates
library( here )      # local directory
library( gtsummary ) # for descriptive table

# ----
# read the files

path <- "deportation-wrangling/deportation-data-raw/"
arrest_dat <- read_parquet( here( paste0( path, "arrest.parquet" ) ) )
detention_dat <- read_parquet( here( paste0( path, "detention.parquet" ) ) )



# ---------------------------------------------------- #
# Dealing with missing ids, duplicate cases, etc.

# ----
# drop cases with missing unique ids

# table( is.na( arrest_dat$unique_identifier ) )
arrest_dat <- arrest_dat %>%
  filter( !is.na( unique_identifier ) )

# table( is.na( detention_dat$unique_identifier ) )
detention_dat <- detention_dat %>%
  filter( !is.na( unique_identifier ) )


# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)

# take a look at duplicates for arrest records
arrest_dat %>%
  count(unique_identifier) %>%
  filter(n > 1) |> 
  count( n, name = "num_ids" )

# take a look at duplicates for detention records
detention_dat %>%
  count(unique_identifier) %>%
  filter(n > 1) |> 
  count( n, name = "num_ids" )

# NEED TO MAKE A DECISION ABOUT THESE DUPLICATE CASES


# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)
# !!!!!!!!@#^$*%(^)%(%&#T&%@)#*&^$)@(#*&$(*@&#)$)


# ---------------------------------------------------- #
# take the variables you want for teh analysis

arrest_dat <- arrest_dat |> 
  select( 
    unique_identifier, apprehension_date, citizenship_country 
    )

detention_dat <- detention_dat |> 
  select( 
    unique_identifier, entry_date, departed_date, 
    birth_year, case_ina_236c_yes_no, book_in_criminality, 
    final_program, book_in_date_time_first, book_out_date_time_last,
    msc_charge_date
    )



# ---------------------------------------------------- #
# reshaping cases to be able to merge

# the raw data are in long format where each row represents
# a incident and there are individuals who have multiple incidents.
# the data are first reshaped to wide and then merged and then
# they are reshaped back to long to have the correct file structure.


# reshape the arrest data to wide
w_arrest_dat <- arrest_dat %>%
  arrange(unique_identifier) %>%
  group_by(unique_identifier) %>%
  mutate(event_num = row_number()) %>%
  ungroup()

w_arrest_dat <- w_arrest_dat %>%
  pivot_wider(
    names_from = event_num,
    values_from = setdiff(names(w_arrest_dat),
                          c("unique_identifier", "event_num"))
  )

# reshape the detention data to wide
w_detention_dat <- detention_dat %>%
  arrange(unique_identifier) %>%
  group_by(unique_identifier) %>%
  mutate(event_num = row_number()) %>%
  ungroup()

w_detention_dat <- w_detention_dat %>%
  pivot_wider(
    names_from = event_num,
    values_from = setdiff(names(w_detention_dat),
                          c("unique_identifier", "event_num"))
  )


# merge the two wide data sets
merged_dat <- inner_join( w_arrest_dat, w_detention_dat, by = "unique_identifier" )


# reshape the merged data to long
long_dat <- merged_dat %>%
  pivot_longer(
    cols = -unique_identifier,
    names_to = c(".value", "event_num"),
    names_pattern = "^(.*)_([0-9]+)$"
  ) %>%
  arrange(unique_identifier, event_num) %>%
  filter(!if_all(-c(unique_identifier, event_num), is.na))


# ---------------------------------------------------- #
# cleaning and creating variables

# year for entry
long_dat <- long_dat %>%
  mutate(
    entry_year = year(  entry_date )
  )

# year departed
long_dat <- long_dat %>%
  mutate(
    departed_year = year(  departed_date )
  )

# years in the US
# there are many cases missing on this variable
# table( is.na( long_dat$years_in_us ) )
long_dat <- long_dat %>%
  mutate(
    years_in_us = departed_year - entry_year
  )

# age at migration
# there are many cases missing on this variable
# table( is.na( long_dat$age_at_migration ) )
long_dat <- long_dat %>%
  mutate(
    age_at_migration = entry_year - birth_year
  )

# year of charge
long_dat <- long_dat %>%
  mutate(
    charge_year = year(  msc_charge_date )
  )

# rename case variable and convert to logical
long_dat <- long_dat %>%
  mutate(
    mandatory_detention = if_else(
      case_ina_236c_yes_no == "Y",
      1L,
      0L,
      missing = NA_integer_
    )
  )

# number of days in detention
long_dat <- long_dat %>%
  mutate(
    time_in_detention = as.numeric(
      as_date( book_out_date_time_last ) -  as_date( book_in_date_time_first ) )
  )

# apprehension month
long_dat <- long_dat %>%
  mutate(
    apprehension_month = month(  apprehension_date )
  )

# apprehension year
long_dat <- long_dat %>%
  mutate(
    apprehension_year = year(  apprehension_date )
  )

# rename nationality variable
long_dat <- long_dat %>%
  rename(
    nationality = citizenship_country
  )


# ---------------------------------------------------- #
# descriptive table

long_dat %>%
  select(
    nationality,
    years_in_us,
    age_at_migration,
    mandatory_detention,
    time_in_detention
  ) %>%
  tbl_summary(
    statistic = list(
      all_continuous() ~ "{mean} (N={N_nonmiss})"
    )
  )

































