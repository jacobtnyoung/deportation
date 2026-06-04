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


# ----
# read the files

path <- "deportation-wrangling/deportation-data-raw/"
arrest_dat <- read_parquet( here( paste0( path, "arrest.parquet" ) ) )
detention_dat <- read_parquet( here( paste0( path, "detention.parquet" ) ) )


# ----
# drop cases with missing unique ids

# table( is.na( arrest_dat$unique_identifier ) )
arrest_dat <- arrest_dat %>%
  filter( !is.na( unique_identifier ) )

# table( is.na( detention_dat$unique_identifier ) )
detention_dat <- detention_dat %>%
  filter( !is.na( unique_identifier ) )



# ----
# stuff to clean up

# take some cases
#n <- 50000
#arrest_dat <- arrest_dat[1:n,]
#detention_dat <- detention_dat[1:n,]

# take a few variables we want from each one

arrest_dat <- arrest_dat |> 
  select( unique_identifier, apprehension_date, citizenship_country )

detention_dat <- detention_dat |> 
  select( unique_identifier, entry_date, departed_date, birth_year, case_ina_236c_yes_no, book_in_criminality, final_program, book_in_date_time_first, book_out_date_time_last )


# take a look at duplicates

arrest_dat %>%
  count(unique_identifier) %>%
  filter(n > 1)

detention_dat %>%
  count(unique_identifier) %>%
  filter(n > 1)


# reshape the data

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


# merge the data

dfs <- inner_join( w_arrest_dat, w_detention_dat, by = "unique_identifier" )

nrow(dfs)
n_distinct(dfs$unique_identifier)


# reshape the data to long

dfs_long <- dfs %>%
  pivot_longer(
    cols = -unique_identifier,
    names_to = c(".value", "event_num"),
    names_pattern = "^(.*)_([0-9]+)$"
  ) %>%
  arrange(unique_identifier, event_num) %>%
  filter(!if_all(-c(unique_identifier, event_num), is.na))

nrow( dfs_long )



HERE: now you need to work on cleaning up the variables to get the
variables that you want. See Krystlynns email












