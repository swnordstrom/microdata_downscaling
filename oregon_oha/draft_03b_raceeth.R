# Script for downscaling race+ethnicity(+age) to county level
# Loosely based on stata script:
# https://github.com/PSU-Population-Research-Center/census_reald/blob/main/03b_raceeth_v21.do
# SN - Nov 2026 scottn@pdx.edu

# --------------------------------------------------------------------------
# Setup

# Loak packages
library(PMEDMrcpp)
library(dplyr)
library(tidyr)
library(purrr)
library(censusapi)

# --- Read in PUMS ---

# Load in raw pums object if it does not already exist
pums_raw = map2(
  # Geographies to read in 
  # All of Oregon (index 1)
  # Washington, Clark County only (index 2)
  .x = list("*", "21101,21102,21103,21104"), # PUMAs
  .y = list('41', '53'),                     # State codes
  .f = \(for_puma_arg, in_state_arg) {
    # Run get_census routine
    getCensus(
      name = "acs/acs5/pums",
      vintage = "2024",
      vars = c(
        "SERIALNO", "SPORDER", "PWGTP", "PUMA",
        "SEX", "AGEP",
        "RACAIAN", "RACPI", "RACWHT", "RACASN", "RACNH",
        "RACSOR", "RACBLK", "RACNUM", "HISP" #,"PGTWP*"
      ),
      region = paste0("public use microdata area:", for_puma_arg),
      regionin = paste0("state:", in_state_arg)
    )
  }
)

# For some reason this works when doing them separately but not with piping. 
# Very strange!
pums_raw = list_rbind(pums_raw) |>
  # Remove redundant puma column
  select(-public_use_microdata_area) |>
  # Change all column names to lowercase
  rename_with(tolower)

# Read in pumac crosswalks
pumac_puma_key   = read.csv('oregon_oha/pumac20_puma_key.csv')
pumac_county_key = read.csv('oregon_oha/pumac20_county_key.csv')

# --- Read in ACS tables ---

# ACS Tables to read in:
# B01001 (total age+sex) + race/ethnicity specific tables (A-I)
acs_table_names = paste0(
  'B01001',
  c('', LETTERS[1:9])
)

# A data frame to run pmap() over
tab_queries = data.frame(
  # Arguments for getCensus(), to get all OR countes + Clark WA
  for_county_arg = c("*", "011"),
  in_state_arg   = c("41", "53")
) |>
  # Replicate the above geographies for each of the specified ACS tables
  # to download.
  merge(y = data.frame(tab = acs_table_names))

# Download and do light processing for each table+geography combo above.
# pmap() will return a list with one data frame per element
acs_tabs_raw = tab_queries |>
  as.list() |>
  pmap(
    # For each geography + table combination,
    .f = \(for_county_arg, in_state_arg, tab) {  
      # run get_census routine to fetch data frames
      getCensus(
        name = "acs/acs5",
        vintage = "2024",
        vars = paste0("group(", tab, ")"),
        region = paste0("county:", for_county_arg),
        regionin = paste0("state:", in_state_arg)
      )
    }
  ) 

# Read in renamed table shell to get ACS column labels
acs_shell = read.csv('oregon_oha/renamed_tables.csv')

# --------------------------------------------------------------------------
# Processing objects

# Format the raw tables.
acs_tabs = acs_tabs_raw |>
  map(
    # Select relevant columns and pivot to longer form
    # and modify M such that any negative value is set to 1
    ~ . |>
      # Note: not including the county name column here
      select(state, county, matches('\\d[EM]$')) |>
      pivot_longer(matches('\\d[EM]$'), names_to = 'varb') |>
      separate_wider_regex(varb, c(varb = '.*', em = '.$')) |>
      pivot_wider(names_from = em, values_from = value) |>
      mutate(M = ifelse(M < 0, 1, M))
  ) |>
  # map() above returns a list. 
  # Now, combine these lists into a single data frame with list_rbind()
  list_rbind() |>
  # Merge this data frame with the shell to get the variable names
  merge(
    y = acs_shell,
    by.x = 'varb', by.y = 'Unique.ID', all.x = TRUE
  ) |>  
  # Change 'Under' to '0 to' and add zero to single-digit ages
  mutate(
    Label = gsub('[Uu]nder', '0 to', Label),
    Label = gsub('\\: (\\d{1}) ', ': 0\\1 ', Label)
  )

# Extract age bins

# Finest age bins (used for B01001)
age_bins_all = acs_tabs |>
  filter(Table.ID %in% 'B01001') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Coarser age bins (used in age-sex-race/eth breakdowns)
age_bins_race_eth = acs_tabs |>
  filter(Table.ID %in% 'B01001A') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Format and recode PUMS variables
pums_tab = pums_raw |>
  # Add in coding variables
  mutate(
    # -- Combine NH and PI into NHPI
    racnhpi = as.logical(racnh + racpi),
    # --- Change race + ethnicity columns to logicals
    # # Race (except for racnum) is already 0/1
    across(matches('^rac(?!num)', perl = TRUE), as.logical),
    # Racnum (two or more races) or Hispanic idenity
    # apply only where the value is greater than 1
    across(c(racnum, hisp), ~ as.logical(. > 1)),
    # --- Add in variable recodes to match labels in ACS
    # Sex
    sex_var = factor(sex, labels = c('male', 'female')),
    # Age (fine-binning for B01001)
    age_all_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_all), Inf), 
      labels = age_bins_all, right = FALSE
    ),
    # Age (coarser binning for B01001X)
    age_sub_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_race_eth), Inf), 
      labels = age_bins_race_eth, right = FALSE
    )
  ) |>
  # Remove the (now superfluous) racnh, racpi columns
  select(-c(racnh, racpi))

# Format this table into a matrix with a series of pivoting
pums_mat = pums_tab |>
  # First, make columns to pivot
  mutate(
    # --- B01001
    # Total
    b01001_total = 1,
    # Sex
    b01001_sex_col = sex_var,
    b01001_sex_one = 1,
    # Sex by age
    b01001_sex_age_sex = sex_var,
    b01001_sex_age_age = age_all_var,
    b01001_sex_age_one = 1,
    # --- B01001A (White alone)
    # Total
    b01001a_total = as.numeric(racwht & !racnum),
    # Sex
    b01001a_sex_col = sex_var,
    b01001a_sex_one = as.numeric(racwht & !racnum),
    # Sex-age
    b01001a_sex_age_sex = sex_var,
    b01001a_sex_age_age = age_sub_var,
    b01001a_sex_age_one = as.numeric(racwht & !racnum),
    # --- B01001B (Black alone)
    # Total
    b01001b_total = as.numeric(racblk & !racnum),
    # Sex
    b01001b_sex_col = sex_var,
    b01001b_sex_one = as.numeric(racblk & !racnum),
    # Sex-age
    b01001b_sex_age_sex = sex_var,
    b01001b_sex_age_age = age_sub_var,
    b01001b_sex_age_one = as.numeric(racblk & !racnum),
    # --- B01001C (American Indian/Alaska Native)
    # Total
    b01001c_total = as.numeric(racaian & !racnum),
    # Sex
    b01001c_sex_col = sex_var,
    b01001c_sex_one = as.numeric(racaian & !racnum),
    # Sex-age
    b01001c_sex_age_sex = sex_var,
    b01001c_sex_age_age = age_sub_var,
    b01001c_sex_age_one = as.numeric(racaian & !racnum),
    # --- B01001D (Asian alone)
    # Total
    b01001d_total = as.numeric(racasn & !racnum),
    # Sex
    b01001d_sex_col = sex_var,
    b01001d_sex_one = as.numeric(racasn & !racnum),
    # Sex-age
    b01001d_sex_age_sex = sex_var,
    b01001d_sex_age_age = age_sub_var,
    b01001d_sex_age_one = as.numeric(racasn & !racnum),
    # --- B01001E (Native Hawaiian/Pacific Islander alone)
    # Total
    b01001e_total = as.numeric(racnhpi & !racnum),
    # Sex
    b01001e_sex_col = sex_var,
    b01001e_sex_one = as.numeric(racnhpi & !racnum),
    # Sex-age
    b01001e_sex_age_sex = sex_var,
    b01001e_sex_age_age = age_sub_var,
    b01001e_sex_age_one = as.numeric(racnhpi & !racnum),
    # --- B01001F (some other race alone)
    # Total
    b01001f_total = as.numeric(racsor & !racnum),
    # Sex
    b01001f_sex_col = sex_var,
    b01001f_sex_one = as.numeric(racsor & !racnum),
    # Sex-age
    b01001f_sex_age_sex = sex_var,
    b01001f_sex_age_age = age_sub_var,
    b01001f_sex_age_one = as.numeric(racsor & !racnum),
    # --- B01001G (Two or more races)
    # Total
    b01001g_total = as.numeric(racnum),
    # Sex
    b01001g_sex_col = sex_var,
    b01001g_sex_one = as.numeric(racnum),
    # Sex-age
    b01001g_sex_age_sex = sex_var,
    b01001g_sex_age_age = age_sub_var,
    b01001g_sex_age_one = as.numeric(racnum),
    # --- B01001H (White non-hispanic)
    # Total
    b01001h_total = as.numeric(racwht & !hisp & !racnum),
    # Sex
    b01001h_sex_col = sex_var,
    b01001h_sex_one = as.numeric(racwht & !hisp & !racnum),
    # Sex-age
    b01001h_sex_age_sex = sex_var,
    b01001h_sex_age_age = age_sub_var,
    b01001h_sex_age_one = as.numeric(racwht & !hisp & !racnum),
    # --- B01001I (Hispanic)
    # Total
    b01001i_total = as.numeric(hisp),
    # Sex
    b01001i_sex_col = sex_var,
    b01001i_sex_one = as.numeric(hisp),
    # Sex-age
    b01001i_sex_age_sex = sex_var,
    b01001i_sex_age_age = age_sub_var,
    b01001i_sex_age_one = as.numeric(hisp)
  ) |>
  # Pivot
  # --- B01001
  pivot_wider(
    names_from = b01001_sex_col, values_from = b01001_sex_one,
    names_prefix = 'b01001_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001_sex_age_sex, b01001_sex_age_age),
    values_from = b01001_sex_age_one,
    names_prefix = 'b01001_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001A
  pivot_wider(
    names_from = b01001a_sex_col, values_from = b01001a_sex_one,
    names_prefix = 'b01001a_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001a_sex_age_sex, b01001a_sex_age_age),
    values_from = b01001a_sex_age_one,
    names_prefix = 'b01001a_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001B
  pivot_wider(
    names_from = b01001b_sex_col, values_from = b01001b_sex_one,
    names_prefix = 'b01001b_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001b_sex_age_sex, b01001b_sex_age_age),
    values_from = b01001b_sex_age_one,
    names_prefix = 'b01001b_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001C
  pivot_wider(
    names_from = b01001c_sex_col, values_from = b01001c_sex_one,
    names_prefix = 'b01001c_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001c_sex_age_sex, b01001c_sex_age_age),
    values_from = b01001c_sex_age_one,
    names_prefix = 'b01001c_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001D
  pivot_wider(
    names_from = b01001d_sex_col, values_from = b01001d_sex_one,
    names_prefix = 'b01001d_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001d_sex_age_sex, b01001d_sex_age_age),
    values_from = b01001d_sex_age_one,
    names_prefix = 'b01001d_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001E
  pivot_wider(
    names_from = b01001e_sex_col, values_from = b01001e_sex_one,
    names_prefix = 'b01001e_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001e_sex_age_sex, b01001e_sex_age_age),
    values_from = b01001e_sex_age_one,
    names_prefix = 'b01001e_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001F
  pivot_wider(
    names_from = b01001f_sex_col, values_from = b01001f_sex_one,
    names_prefix = 'b01001f_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001f_sex_age_sex, b01001f_sex_age_age),
    values_from = b01001f_sex_age_one,
    names_prefix = 'b01001f_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001G
  pivot_wider(
    names_from = b01001g_sex_col, values_from = b01001g_sex_one,
    names_prefix = 'b01001g_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001g_sex_age_sex, b01001g_sex_age_age),
    values_from = b01001g_sex_age_one,
    names_prefix = 'b01001g_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001H
  pivot_wider(
    names_from = b01001h_sex_col, values_from = b01001h_sex_one,
    names_prefix = 'b01001h_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001h_sex_age_sex, b01001h_sex_age_age),
    values_from = b01001h_sex_age_one,
    names_prefix = 'b01001h_', names_sort = TRUE, values_fill = 0
  ) |>
  # --- B01001I
  pivot_wider(
    names_from = b01001i_sex_col, values_from = b01001i_sex_one,
    names_prefix = 'b01001i_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c(b01001i_sex_age_sex, b01001i_sex_age_age),
    values_from = b01001i_sex_age_one,
    names_prefix = 'b01001i_', names_sort = TRUE, values_fill = 0
  )

# Add Pumac (puma-combined) information to both data objects

# PUMS (X)
pums_mat = merge(
  x = pums_mat |> mutate(puma_num = as.numeric(puma)), 
  y = pumac_puma_key |> select(state, puma, pumac),
  by.x = c('state', 'puma_num'), by.y = c('state', 'puma')
) |>
  # Re-sort columns:
  select(
    serialno, sporder, pumac, pwgtp, 
    matches(paste0('^', tolower(acs_table_names), '_'))
  ) |>
  arrange(serialno, sporder)

# ACS tables (Y)
acs_tabs = merge(
  x = acs_tabs |> mutate(county_num = as.numeric(county)),
  y = pumac_county_key,
  by.x = c('state', 'county_num'), by.y = c('state', 'county')
) |>
  # Sort rows
  arrange(Table.ID, Indent, Line, pumac, state, county) |>
  select(-county) |>
  rename(county = county_num)


# Code to check to make sure rows and columns are aligned:

# # dim(pums_mat)
# # acs_tabs |> filter(state %in% 53) |> nrow()
# 
# cbind(
#   data.frame(pums_lab = names(pums_mat)[-(1:4)]),
#   acs_tabs |> filter(state %in% 53) |> select(acs_tab = Table.ID, acs_lab = Label)
# )
# # This looks correct to me.
# # (to do: add comment detailing what this *should* look like when properly aligned)


# --------------------------------------------------------------------------
# Split model objects and run model fitting

# Split our models by PUMAC
pums_split = split(pums_mat, ~ pumac)
acs_split  = split(acs_tabs, ~ pumac)

# Iterate over lists to fit a model for each PUMA
race_ethn_mods = map2(
  .x = pums_split,
  .y = acs_split,
  .f = function(x, y) {
    
    # # # define variables
    # total universe size
    N = y %>% filter(!Indent) %>% distinct(state, county, .keep_all = TRUE) %>% pull(E) %>% sum()
    # PUMS sample size
    n = nrow(x)
    # Number of subgeographies
    J = y %>% distinct(state, county) %>% nrow()
    
    # # # Prepare response and margins of error
    # Response
    Y = y$E / N
    # Error matrix
    v = (y$M * n / (N^2)) %>%
      Matrix::.sparseDiagonal(n = length(.)) %>% 
      as('generalMatrix')
    
    # # # Prepare PUMS data
    # Prepare X matrix
    X = kronecker(t(as.matrix(x[, -(1:4)])), Matrix::.sparseDiagonal(n = J)) %>%
      t() %>%
      as('dgCMatrix')
    # prior weights
    q = list(x$pwgtp, y$E[y$varb %in% 'B01001_001']) |>
      sapply(\(x) x / sum(x)) |>
      reduce(`%o%`) |>
      t() |>
      matrix(ncol = 1)
    
    return(PMEDM_solve(X, Y, v, q, opt = list(tr_rad = 2)))
  }
)

# --------------------------------------------------------------------------
# Model evaluation and extraction

# # Create an object for evaluating constraints:
# race_ethn_constraints = map2(
#   .x = race_ethn_mods,
#   .y = acs_split,
#   .f = function(fit_obj, cons_df) {
#     # Wrapper function for putting constraints and model fits/predictions
#     N = cons_df %>% filter(!Indent) %>% distinct(state, county, .keep_all = TRUE) %>% pull(E) %>% sum()
#     cons_df$pred = fit_obj$pred * N
#     cons_df
#   }
# )
# 
# race_ethn_constraints |>
#   list_rbind() |>
#   filter(abs(E - pred) > M)
# # These are all cases of missing samples.
