# https://github.com/PSU-Population-Research-Center/census_reald/blob/main/03c_disab_v20.do

# --------------------------------------------------------------------------
# Setup

# Load packages
library(PMEDMrcpp)
library(dplyr)
library(tidyr)
library(purrr)
library(censusapi)

# --- Read in wrapper functions
source('oregon_oha/pmedm_wrapper_functions.R')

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
        "RACSOR", "RACBLK",
        "HISP", "RAC1P",
        paste0("HINS", 1:7),
        "DIS", "DEAR", "DEYE", "DOUT", "DPHY", "DREM", "DDRS",
        "TYPEHUGQ", "MIL",
        # Get a memory limit error when trying all 80
        paste0("PWGTP", 1:10)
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
acs_table_names = c(
  "B01001",
  paste0("B", 18101:18107), "C18108",
  "B27001", paste0("C27001", LETTERS[1:9]),
  "C27007"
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

# Get age bins for PUMS

# Finest age bins (used for B01001)
age_bins_all = acs_tabs |>
  filter(Table.ID %in% 'B01001') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Age bins for disability tables
age_bins_disb = acs_tabs |>
  filter(Table.ID %in% 'B18101') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Age bins for number of disabilities table
age_bins_ndis = acs_tabs |>
  filter(Table.ID %in% 'C18108') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('(\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Age bins for health insurance coverage
age_bins_hins_cov = acs_tabs |>
  filter(Table.ID %in% 'B27001') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Reduced health insurance coverage tables
age_bins_hins_subs = acs_tabs |>
  filter(Table.ID %in% 'C27007') |>
  distinct(Label) |>
  filter(grepl('\\d', Label)) |>
  mutate(age = gsub('.+\\: (\\d{1,2}) .+', '\\1', Label)) |>
  distinct(age) |>
  pull(age)

# Cut out redundant columns (ACS counts)
acs_tabs = acs_tabs |>
  filter(
    !(
      # Remove indent levels 0 and 1 for select disability columns
      (grepl('[Bb]1810[2356]', Table.ID) & Indent < 3) |
        (grepl('[Cc]18108', Table.ID) & Indent < 1) |
        (grepl('[Bb]27001', Table.ID) & Indent < 2) |
        (grepl('[Cc]27007', Table.ID) & Indent < 2)
    )
  )

# Processing PUMS

# Make a data frame with recoded variables
pums_vars = pums_raw |>
  # Add in coding variables
  # First: using rowwise() to get number of disabilities
  rowwise() |>
  mutate(dcount = sum(c(deye, dear, dphy, dout, ddrs, drem) == 1, na.rm = TRUE)) |>
  ungroup() |>
  mutate(
    # Change Hispanic to logical yes/no
    hisp = as.logical(hisp > 1),
    # --- Add in variable recodes to match labels in ACS
    # Sex
    sex_var = factor(sex, labels = c('male', 'female')),
    # Age (fine-binning for B01001)
    age_all_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_all), Inf), 
      labels = age_bins_all, right = FALSE
    ),
    # Age (full binning for disability tables)
    age_disb_full_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_disb), Inf), 
      labels = age_bins_disb, right = FALSE
    ),
    # Age (binning for disability tables B18104-B18106)
    age_disb_a05_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_disb), Inf), 
      labels = c(NA, age_bins_disb[-1]), right = FALSE
    ),
    # Age (binning for disability table B18107)
    age_disb_a17_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_disb), Inf), 
      labels = c(NA, NA, age_bins_disb[-(1:2)]), right = FALSE
    ),
    # Age (binning for number of disabilities C18108)
    age_ndis_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_ndis), Inf), 
      labels = age_bins_ndis, right = FALSE
    ),
    # Age (health insurance coverage, full range)
    age_hins_all_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_hins_cov), Inf), 
      labels = age_bins_hins_cov, right = FALSE
    ),
    # Age (health insurance coverage, collapsed range)
    age_hins_subs_var = cut(
      x = agep, breaks = c(as.numeric(age_bins_hins_subs), Inf), 
      labels = age_bins_hins_subs, right = FALSE
    ),
    # B18101: with/without disability
    disb_var = factor(
      case_match(dis, 1 ~ 'with.disb', 2 ~ 'wout.disb'),
      levels = c('with.disb', 'wout.disb')
    ),
    # B18102: with/without hearing diff
    diffhear_var = factor(
      case_match(dear, 1 ~ 'with.heard', 2 ~ 'wout.heard'),
      levels = c('with.heard', 'wout.heard')
    ),
    # B18103: with/without hearing diff
    diffvisn_var = factor(
      case_match(deye, 1 ~ 'with.visnd', 2 ~ 'wout.visnd'),
      levels = c('with.visnd', 'wout.visnd')
    ),
    # B18104: with/without cognitive diff
    diffcogn_var = factor(
      case_match(drem, 1 ~ 'with.cognd', 2 ~ 'wout.cognd', NA ~ NA),
      levels = c('with.cognd', 'wout.cognd', NA)
    ),
    # B18105: with/without mobility diff
    diffphys_var = factor(
      case_match(dphy, 1 ~ 'with.physd', 2 ~ 'wout.physd', NA ~ NA),
      levels = c('with.physd', 'wout.physd', NA)
    ),
    # B18106: with/without self-care diff
    diffself_var = factor(
      case_match(ddrs, 1 ~ 'with.selfd', 2 ~ 'wout.selfd', NA ~ NA),
      levels = c('with.selfd', 'wout.selfd', NA)
    ),
    # B18107: with/without independent living diff
    diffindp_var = factor(
      case_match(dout, 1 ~ 'with.indpd', 2 ~ 'wout.indpd', NA ~ NA),
      levels = c('with.indpd', 'wout.indpd', NA)
    ),
    # C18108: number of disabilities
    ndiff_var = factor(
      case_when(dcount > 1 ~ 'two.plus.disb', dcount == 1 ~ 'one.disb', !dcount ~ 'no.disb'),
      levels = c('one.disb', 'two.plus.disb', 'no.disb')
    ),
    # B27001: any health insurance yes/no
    hins_var = factor(
      ifelse(
        if_any(matches('^hins\\d+$'), ~ . < 2),
        'with.hins',
        'wout.hins'
      ),
      levels = c('with.hins', 'wout.hins')
    ),
    # Medicaid/needs test (C27007) uses hins4 variable
    hins_medc_var = factor(
      ifelse(hins4 < 2, 'with.medc', 'wout.medc'),
      levels = c('with.medc', 'wout.medc')
    ),
    # Civilian noninstitutionalized (CNI) flag
    cni_num = as.numeric(typehugq != 2 & mil != 1)
  )

# Make pums matrix
pums_mat = pums_vars |>
  # Make columns to pivot
  mutate(
    # --- B01001 (sex-age)
    # Total
    b01001_total = 1,
    # Sex
    b01001_sex_col = sex_var,
    b01001_sex_one = 1,
    # Sex-age
    b01001_sex_age_sex = sex_var,
    b01001_sex_age_age = age_all_var,
    b01001_sex_age_one = 1,
    # --- B18101 (sex-age-disability)
    # Total (CNI)
    b18101_total = cni_num,
    # Sex
    b18101_sex_col = sex_var,
    b18101_sex_one = cni_num,
    # Sex-age
    b18101_sex_age_sex = sex_var,
    b18101_sex_age_age = age_disb_full_var,
    b18101_sex_age_one = cni_num,
    # Sex-age-disability
    b18101_sex_age_dis_sex = sex_var,
    b18101_sex_age_dis_age = age_disb_full_var,
    b18101_sex_age_dis_dis = disb_var,
    b18101_sex_age_dis_one = cni_num,
    # --- B18102 (sex-age-hearing disability)
    # Will ONLY do the leaves here i.e. sex-age-hearing disb
    # (redundant with b18101)
    # Sex-age-hearing difficulty
    b18102_sex_age_hdis_sex  = sex_var,
    b18102_sex_age_hdis_age  = age_disb_full_var,
    b18102_sex_age_hdis_hdis = diffhear_var,
    b18102_sex_age_hdis_one  = cni_num,
    # --- B18103 (sex-age-seeing disability)
    # Will ONLY do the leaves here i.e. sex-age-seeing disb
    # (redundant with b18101)
    # Sex-age-seeing difficulty
    b18103_sex_age_vdis_sex  = sex_var,
    b18103_sex_age_vdis_age  = age_disb_full_var,
    b18103_sex_age_vdis_vdis = diffvisn_var,
    b18103_sex_age_vdis_one  = cni_num,
    # --- B18104 (sex-age-cognitive difficulty)
    # (Will do all columns here because the universe is different)
    # Total
    b18104_total = cni_num * as.numeric(agep >= 5),
    # Sex
    b18104_sex_col = sex_var,
    b18104_sex_one = cni_num * as.numeric(agep >= 5),
    # Sex-age
    b18104_sex_age_sex = sex_var,
    b18104_sex_age_age = age_disb_a05_var,
    b18104_sex_age_one = cni_num * as.numeric(agep >= 5),
    # Sex-age-cognitive difficulty
    b18104_sex_age_cdis_sex  = sex_var,
    b18104_sex_age_cdis_age  = age_disb_a05_var,
    b18104_sex_age_cdis_cdis = diffcogn_var,
    b18104_sex_age_cdis_one  = cni_num * as.numeric(agep >= 5),
    # --- B18105 (sex-age-ambulatory/physical mobility diff)
    # (will only do leaves here because other cols are redundant
    # with b18104)
    b18105_sex_age_pdis_sex  = sex_var,
    b18105_sex_age_pdis_age  = age_disb_a05_var,
    b18105_sex_age_pdis_pdis = diffphys_var,
    b18105_sex_age_pdis_one  = cni_num * as.numeric(agep >= 5),
    # --- B18106 (sex-age-self-care difficulty)
    # (will only do leaves here because other cols are redundant
    # with b18104)
    b18106_sex_age_sdis_sex  = sex_var,
    b18106_sex_age_sdis_age  = age_disb_a05_var,
    b18106_sex_age_sdis_sdis = diffself_var,
    b18106_sex_age_sdis_one  = cni_num * as.numeric(agep >= 5),
    # --- B18107 (sex-age-independent living difficulty)
    # Total (universe: CNI 18+)
    b18107_total = cni_num * as.numeric(agep >= 18),
    # Sex
    b18107_sex_col = sex_var,
    b18107_sex_one = cni_num * as.numeric(agep >= 18),
    # Sex-age
    b18107_sex_age_sex = sex_var,
    b18107_sex_age_age = age_disb_a17_var,
    b18107_sex_age_one = cni_num * as.numeric(agep >= 18),
    # Sex-age-independent living difficulty
    b18107_sex_age_idis_sex  = sex_var,
    b18107_sex_age_idis_age  = age_disb_a17_var,
    b18107_sex_age_idis_idis = diffindp_var,
    b18107_sex_age_idis_one  = cni_num * as.numeric(agep >= 18),
    # --- C18108 (age-number of disabilities)
    # (total is the same as the b18101 total)
    # Age
    c18108_age_col = age_ndis_var,
    c18108_age_one = cni_num,
    # Age-number of disabilities
    c18108_age_ndis_age  = age_ndis_var,
    c18108_age_ndis_ndis = ndiff_var,
    c18108_age_ndis_one  = cni_num,
    # --- B27001 (Sex-age-health insurance)
    # (Only doing age and age-insurance breakdowns
    # because the total and sex are redundant with b18101)
    # Sex-age
    b27001_sex_age_sex = sex_var,
    b27001_sex_age_age = age_hins_all_var,
    b27001_sex_age_one = cni_num,
    # Sex-age-health insurnace coverage
    b27001_sex_age_hins_sex  = sex_var,
    b27001_sex_age_hins_age  = age_hins_all_var,
    b27001_sex_age_hins_hins = hins_var,
    b27001_sex_age_hins_one  = cni_num,
    # --- C27001 (Sex-age-health insurance, white only)
    # Total (universe: white alone CNI)
    c27001a_total = cni_num * as.numeric(rac1p %in% 1),
    # Age
    c27001a_age_col = age_hins_subs_var,
    c27001a_age_one = cni_num * as.numeric(rac1p %in% 1),
    # Age-hins
    c27001a_age_hins_age  = age_hins_subs_var,
    c27001a_age_hins_hins = hins_var,
    c27001a_age_hins_one  = cni_num * as.numeric(rac1p %in% 1),
    # --- C27001B (Sex-age-health insurance, Black only)
    # Total (universe: Black alone CNI)
    c27001b_total = cni_num * as.numeric(rac1p %in% 2),
    # Age
    c27001b_age_col = age_hins_subs_var,
    c27001b_age_one = cni_num * as.numeric(rac1p %in% 2),
    # Age-hins
    c27001b_age_hins_age  = age_hins_subs_var,
    c27001b_age_hins_hins = hins_var,
    c27001b_age_hins_one  = cni_num * as.numeric(rac1p %in% 2),
    # --- C27001C (Sex-age-health insurance, AIAN)
    # Total (universe: AIAN alone CNI)
    c27001c_total = cni_num * as.numeric(rac1p %in% 3:5),
    # Age
    c27001c_age_col = age_hins_subs_var,
    c27001c_age_one = cni_num * as.numeric(rac1p %in% 3:5),
    # Age-hins
    c27001c_age_hins_age  = age_hins_subs_var,
    c27001c_age_hins_hins = hins_var,
    c27001c_age_hins_one  = cni_num * as.numeric(rac1p %in% 3:5),
    # --- C27001D (Sex-age-health insurance, Asian)
    # Total (universe: Asian alone CNI)
    c27001d_total = cni_num * as.numeric(rac1p %in% 6),
    # Age
    c27001d_age_col = age_hins_subs_var,
    c27001d_age_one = cni_num * as.numeric(rac1p %in% 6),
    # Age-hins
    c27001d_age_hins_age  = age_hins_subs_var,
    c27001d_age_hins_hins = hins_var,
    c27001d_age_hins_one  = cni_num * as.numeric(rac1p %in% 6),
    # --- C27001E (Sex-age-health insurance, NHPI)
    # Total (universe: white alone CNI)
    c27001e_total = cni_num * as.numeric(rac1p %in% 7),
    # Age
    c27001e_age_col = age_hins_subs_var,
    c27001e_age_one = cni_num * as.numeric(rac1p %in% 7),
    # Age-hins
    c27001e_age_hins_age  = age_hins_subs_var,
    c27001e_age_hins_hins = hins_var,
    c27001e_age_hins_one  = cni_num * as.numeric(rac1p %in% 7),
    # --- C27001F (Sex-age-health insurance, some other race)
    # Total (universe: SOR alone CNI)
    c27001f_total = cni_num * as.numeric(rac1p %in% 8),
    # Age
    c27001f_age_col = age_hins_subs_var,
    c27001f_age_one = cni_num * as.numeric(rac1p %in% 8),
    # Age-hins
    c27001f_age_hins_age  = age_hins_subs_var,
    c27001f_age_hins_hins = hins_var,
    c27001f_age_hins_one  = cni_num * as.numeric(rac1p %in% 8),
    # --- C27001G (Sex-age-health insurance, two or more races)
    # Total (universe: two or more alone CNI)
    c27001g_total = cni_num * as.numeric(rac1p %in% 9),
    # Age
    c27001g_age_col = age_hins_subs_var,
    c27001g_age_one = cni_num * as.numeric(rac1p %in% 9),
    # Age-hins
    c27001g_age_hins_age  = age_hins_subs_var,
    c27001g_age_hins_hins = hins_var,
    c27001g_age_hins_one  = cni_num * as.numeric(rac1p %in% 9),
    # --- C27001H (Sex-age-health insurance, nonhispanic white alone)
    # Total (universe: nonhispanic white alone CNI)
    c27001h_total = cni_num * as.numeric(rac1p %in% 1) * as.numeric(!hisp),
    # Age
    c27001h_age_col = age_hins_subs_var,
    c27001h_age_one = cni_num * as.numeric(rac1p %in% 1) *  as.numeric(!hisp),
    # Age-hins
    c27001h_age_hins_age  = age_hins_subs_var,
    c27001h_age_hins_hins = hins_var,
    c27001h_age_hins_one  = cni_num * as.numeric(rac1p %in% 1) *  as.numeric(!hisp),
    # --- C27001I (Sex-age-health insurance, Hispanic)
    # Total (universe: Hispanic CNI)
    c27001i_total = cni_num * as.numeric(hisp),
    # Age
    c27001i_age_col = age_hins_subs_var,
    c27001i_age_one = cni_num * as.numeric(hisp),
    # Age-hins
    c27001i_age_hins_age  = age_hins_subs_var,
    c27001i_age_hins_hins = hins_var,
    c27001i_age_hins_one  = cni_num * as.numeric(hisp),
    # --- C27007 (Medicaid/means-tested health care by sex-age)
    # (total and sex are redundant with B27001)
    # Sex-age
    c27007_sex_age_sex = sex_var,
    c27007_sex_age_age = age_hins_subs_var,
    c27007_sex_age_one = cni_num,
    # Sex-age-means tested health insurance
    c27007_sex_age_hins_sex  = sex_var,
    c27007_sex_age_hins_age  = age_hins_subs_var,
    c27007_sex_age_hins_hins = hins_medc_var,
    c27007_sex_age_hins_one  = cni_num
  ) |>
  # --- Pivot
  # B01001
  pivot_wider(
    names_from = 'b01001_sex_col', values_from = 'b01001_sex_one',
    names_prefix = 'b01001_', names_sort = TRUE, values_fill = 0
  )  |>
  pivot_wider(
    names_from = c('b01001_sex_age_sex', 'b01001_sex_age_age'),
    values_from = 'b01001_sex_age_one',
    names_prefix = 'b01001_', names_sort = TRUE, values_fill = 0
  ) |>
  # B18101
  pivot_wider(
    names_from = 'b18101_sex_col', values_from = 'b18101_sex_one',
    names_prefix = 'b18101_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('b18101_sex_age_sex', 'b18101_sex_age_age'),
    values_from = 'b18101_sex_age_one',
    names_prefix = 'b18101_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('b18101_sex_age_dis_sex', 'b18101_sex_age_dis_age', 'b18101_sex_age_dis_dis'),
    values_from = 'b18101_sex_age_dis_one',
    names_prefix = 'b18101_', names_sort = TRUE, values_fill = 0
  ) |>
  # B18102
  pivot_wider(
    names_from = c('b18102_sex_age_hdis_sex', 'b18102_sex_age_hdis_age', 'b18102_sex_age_hdis_hdis'),
    values_from = 'b18102_sex_age_hdis_one',
    names_prefix = 'b18102_', names_sort = TRUE, values_fill = 0
  ) |>
  # B18103
  pivot_wider(
    names_from = c('b18103_sex_age_vdis_sex', 'b18103_sex_age_vdis_age', 'b18103_sex_age_vdis_vdis'),
    values_from = 'b18103_sex_age_vdis_one',
    names_prefix = 'b18103_', names_sort = TRUE, values_fill = 0
  ) |>
  # B18104
  pivot_wider(
    names_from = 'b18104_sex_col', values_from = 'b18104_sex_one',
    names_prefix = 'b18104_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('b18104_sex_age_sex', 'b18104_sex_age_age'),
    values_from = 'b18104_sex_age_one',
    names_prefix = 'b18104_', names_sort = TRUE, values_fill = 0
  ) |>
  # Remove not-in-universe columns
  select(-matches('\\_NA$', ignore.case = FALSE)) |>
  pivot_wider(
    names_from = c('b18104_sex_age_cdis_sex', 'b18104_sex_age_cdis_age', 'b18104_sex_age_cdis_cdis'),
    values_from = 'b18104_sex_age_cdis_one',
    names_prefix = 'b18104_', names_sort = TRUE, values_fill = 0
  ) |>
  # Remove not-in-universe columns
  select(-matches('\\_NA$', ignore.case = FALSE)) |>
  # B18105
  pivot_wider(
    names_from = c('b18105_sex_age_pdis_sex', 'b18105_sex_age_pdis_age', 'b18105_sex_age_pdis_pdis'),
    values_from = 'b18105_sex_age_pdis_one',
    names_prefix = 'b18105_', names_sort = TRUE, values_fill = 0
  ) |>
  # Remove not-in-universe columns
  select(-matches('NA$', ignore.case = FALSE)) |>
  # B18106
  pivot_wider(
    names_from = c('b18106_sex_age_sdis_sex', 'b18106_sex_age_sdis_age', 'b18106_sex_age_sdis_sdis'),
    values_from = 'b18106_sex_age_sdis_one',
    names_prefix = 'b18106_', names_sort = TRUE, values_fill = 0
  ) |>
  # Remove not-in-universe columns
  select(-matches('NA$', ignore.case = FALSE)) |>
  # B18107
  pivot_wider(
    names_from = 'b18107_sex_col', values_from = 'b18107_sex_one',
    names_prefix = 'b18107_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('b18107_sex_age_sex', 'b18107_sex_age_age'),
    values_from = 'b18107_sex_age_one',
    names_prefix = 'b18107_', names_sort = TRUE, values_fill = 0
  ) |>
  # Remove not-in-universe columns
  select(-matches('NA$', ignore.case = FALSE)) |>
  pivot_wider(
    names_from = c('b18107_sex_age_idis_sex', 'b18107_sex_age_idis_age', 'b18107_sex_age_idis_idis'),
    values_from = 'b18107_sex_age_idis_one',
    names_prefix = 'b18107_', names_sort = TRUE, values_fill = 0
  ) |> 
  # Remove not-in-universe columns
  select(-matches('\\_NA', ignore.case = FALSE)) |>
  # C18108
  pivot_wider(
    names_from = 'c18108_age_col', values_from = 'c18108_age_one',
    names_prefix = 'c18108_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c18108_age_ndis_age', 'c18108_age_ndis_ndis'),
    values_from = 'c18108_age_ndis_one',
    names_prefix = 'c18108_', names_sort = TRUE, values_fill = 0
  ) |>
  # B27001
  pivot_wider(
    names_from = c('b27001_sex_age_sex', 'b27001_sex_age_age'),
    values_from = 'b27001_sex_age_one',
    names_prefix = 'b27001_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('b27001_sex_age_hins_sex', 'b27001_sex_age_hins_age', 'b27001_sex_age_hins_hins'),
    values_from = 'b27001_sex_age_hins_one',
    names_prefix = 'b27001_', names_sort = TRUE, values_fill = 0
  ) |> 
  # C27001A
  pivot_wider(
    names_from = 'c27001a_age_col', values_from = 'c27001a_age_one',
    names_prefix = 'c27001a_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001a_age_hins_age', 'c27001a_age_hins_hins'),
    values_from = 'c27001a_age_hins_one',
    names_prefix = 'c27001a_', names_sort = TRUE, values_fill = 0
  ) |> 
  # C27001B
  pivot_wider(
    names_from = 'c27001b_age_col', values_from = 'c27001b_age_one',
    names_prefix = 'c27001b_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001b_age_hins_age', 'c27001b_age_hins_hins'),
    values_from = 'c27001b_age_hins_one',
    names_prefix = 'c27001b_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27001C
  pivot_wider(
    names_from = 'c27001c_age_col', values_from = 'c27001c_age_one',
    names_prefix = 'c27001c_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001c_age_hins_age', 'c27001c_age_hins_hins'),
    values_from = 'c27001c_age_hins_one',
    names_prefix = 'c27001c_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27001D
  pivot_wider(
    names_from = 'c27001d_age_col', values_from = 'c27001d_age_one',
    names_prefix = 'c27001d_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001d_age_hins_age', 'c27001d_age_hins_hins'),
    values_from = 'c27001d_age_hins_one',
    names_prefix = 'c27001d_', names_sort = TRUE, values_fill = 0
  ) |> 
  # C27001E
  pivot_wider(
    names_from = 'c27001e_age_col', values_from = 'c27001e_age_one',
    names_prefix = 'c27001e_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001e_age_hins_age', 'c27001e_age_hins_hins'),
    values_from = 'c27001e_age_hins_one',
    names_prefix = 'c27001e_', names_sort = TRUE, values_fill = 0
  ) |>   
  # C27001F
  pivot_wider(
    names_from = 'c27001f_age_col', values_from = 'c27001f_age_one',
    names_prefix = 'c27001f_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001f_age_hins_age', 'c27001f_age_hins_hins'),
    values_from = 'c27001f_age_hins_one',
    names_prefix = 'c27001f_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27001G
  pivot_wider(
    names_from = 'c27001g_age_col', values_from = 'c27001g_age_one',
    names_prefix = 'c27001g_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001g_age_hins_age', 'c27001g_age_hins_hins'),
    values_from = 'c27001g_age_hins_one',
    names_prefix = 'c27001g_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27001H
  pivot_wider(
    names_from = 'c27001h_age_col', values_from = 'c27001h_age_one',
    names_prefix = 'c27001h_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001h_age_hins_age', 'c27001h_age_hins_hins'),
    values_from = 'c27001h_age_hins_one',
    names_prefix = 'c27001h_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27001I
  pivot_wider(
    names_from = 'c27001i_age_col', values_from = 'c27001i_age_one',
    names_prefix = 'c27001i_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27001i_age_hins_age', 'c27001i_age_hins_hins'),
    values_from = 'c27001i_age_hins_one',
    names_prefix = 'c27001i_', names_sort = TRUE, values_fill = 0
  ) |>
  # C27007
  pivot_wider(
    names_from = c('c27007_sex_age_sex', 'c27007_sex_age_age'),
    values_from = 'c27007_sex_age_one',
    names_prefix = 'c27007_', names_sort = TRUE, values_fill = 0
  ) |>
  pivot_wider(
    names_from = c('c27007_sex_age_hins_sex', 'c27007_sex_age_hins_age', 'c27007_sex_age_hins_hins'),
    values_from = 'c27007_sex_age_hins_one',
    names_prefix = 'c27007_', names_sort = TRUE, values_fill = 0
  ) |>
  select(serialno, sporder, pwgtp, state, puma, all_of(starts_with(tolower(acs_table_names))))

# grep('^[BbCc]\\d+[a-z]?\\_', names(pums_mat), value = TRUE) |>
#   (\(x) gsub('\\_.*$', '', x))() |>
#   table()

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
    matches(paste0('^', tolower(sort(acs_table_names)), '_'))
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

# cbind(
#   data.frame(pums_lab = names(pums_mat)[-(1:4)]),
#   acs_tabs |> filter(state %in% 53) |> select(acs_lab = Label, acs_tab = Table.ID)
# )


# --------------------------------------------------------------------------
# Running main models

# Split our models by PUMAC
pums_split = split(pums_mat, ~ pumac)
acs_split  = split(acs_tabs, ~ pumac)

# Iterate over lists to fit a model for each PUMA
disb_hins_mods = map2(
  .x = pums_split,
  .y = acs_split,
  .f = fit_pmedm
)

# --------------------------------------------------------------------------
# Model evaluation and extraction

# Create an object for evaluating constraints:
disb_hins_constraints = map2(
  .x = disb_hins_mods,
  .y = acs_split,
  .f = function(fit_obj, cons_df) {
    # Wrapper function for putting constraints and model fits/predictions
    N = cons_df %>% filter(!Indent) %>% distinct(state, county, .keep_all = TRUE) %>% pull(E) %>% sum()
    cons_df$pred = fit_obj$pred * N
    cons_df
  }
)

disb_hins_constraints |>
  list_rbind() |>
  filter(abs(E - pred) > M) # |> count(pumac, in_mar = abs(E - pred) <= M)

# Awesome!

serials_split    = map(pums_split, ~ . |> select(serialno, sporder))
geog_names_split = acs_split |>
  map(
    ~ . |> 
      distinct(state, county) |> 
      mutate(gn = paste(state, county, sep = '_')) |> 
      pull(gn)
  )

# Extracting allocations
disb_hins_allocations = pmap(
  .l = list(
    fit_obj = disb_hins_mods,
    serials = serials_split,
    geog_names = geog_names_split
  ),
  .f = extract_allocations
)


# --------------------------------------------------------------------------
# Re-aggregation for generating tables of interest

# Tables:
# - D_A11, D_A3   (disability yes/no)
# - D4_A11, D4_A3 (no disb, 1/2+ hearing/vision/mobility/memory, indp/self-care/per.da/ssi/ltc?)
# - D7_A11, D7_A3 (no disb, hearing/vision/mobility/mem only, two or more excl. IL/SC, IL/SC)
# - DS_A11, DS_A3 (?)
# - H_A3          (health insurance)
# - H_R_A3        (health insurance by race)

# Make age cut variables

# A11: 
a11_bins = c(0, 5, 15, 18, 20, 25, 30, 40, 50, 60, 65)
# A3:
a3_bins  = c(0, 18, 65)

# 
pums_export = merge(
  x = pums_raw |> mutate(puma_num = as.numeric(puma)), 
  y = pumac_puma_key |> select(state, puma, pumac),
  by.x = c('state', 'puma_num'), by.y = c('state', 'puma')
) |>
  # Add in variables for export
  mutate(
    # Age bins
    a11 = cut(agep, breaks = c(a11_bins, Inf), labels = a11_bins, right = FALSE),
    a3  = cut(agep, breaks = c(a3_bins, Inf), labels = a3_bins, right = FALSE)
  ) |>
  # Add in disability information
  # Need to do number of disabilities rowwise
  rowwise() |>
  # Number of disabilities out of: vision, hearing, ambulatory, cognitive
  mutate(ndis_hvmc =  sum(c(deye, dear, dphy, drem) == 1, na.rm = TRUE)) |>
  ungroup() |>
  # Add remaining disability variables
  mutate(
    # Disability flag (any/no) (D)
    disb_flag = dis == 1,
    # Number of hearing, vision, ambulatory, cognitive difficulties (D4)
    disb_hvmc_one = ndis_hvmc == 1,
    disb_hvmn_two_or_more = ndis_hvmc > 1,
    # Independent living or self care difficulty (D4)
    # NOTE: will want to add in perm.da/ssi/ltc
    disb_li_sc = dout == 1 | ddrs == 1,
  ) # |>
  # Add in health insurance variables
  
# Age groups differ...

# --------------------------------------------------------------------------
# For iterating over replicate weights to 
# SCRATCH CODE

peep = (1:10) |>
  as.list() |>
  map(
    function(rep_no) {
      merge(
        pums_mat,
        # `vr` is a temporary name for the column with variance weights
        pums_raw |> select(serialno, sporder, vr = all_of(paste0('pwgtp', rep_no)))
      ) |>
        mutate(pwgtp = vr) |>
        select(-vr) |>
        split(~ pumac)
    }
  )


# Iterate over lists to fit a model for each PUMA
tfits = peep |>
  map(
    ~ map2(
      .x = .,
      .y = acs_split,
      .f = fit_pmedm
    )
)

# Now... want to use map for extracting allocations.

tallos = tfits |>
  map(
    ~ pmap(
      .l = list(
        fit_obj = .,
        serials = serials_split,
        geog_names = geog_names_split
      ),
      .f = extract_allocations
    )
  )
# First level: variance replicate number
# Within each first-level: one entry per PUMAC


# Now... want 
pums_d_a11_split = pums_export |> 
  select(serialno, sporder, pumac, a11, disb_flag) |> 
  split(~ pumac)

trallos = tallos |>
  map(
      ~ map2(
        .x = .,
        .y = pums_d_a11_split,
        .f = \(x, y) merge(x = x, y = y, by = c('serialno', 'sporder'))
      )
  )

testimates = trallos |>
  map(
    ~ map(
      ., 
      ~ . |>
        group_by(geog, a11, disb_flag) |>
        summarise(p = sum(p))
    ) |>
      list_rbind(names_to = 'pumac')
  ) |>
  list_rbind(names_to = 'vr')

testimates |> arrange(pumac, geog, a11, disb_flag)
# yeya, that looks cool

pumac_sizes = acs_tabs |>
  filter(varb %in% 'B01001_001') |>
  group_by(pumac) |>
  summarise(pumac_total = sum(E)) |>
  ungroup()

testimates |> 
  arrange(pumac, geog, a11, disb_flag) |>
  merge(pumac_sizes) |>
  mutate(n = p * pumac_total)

# Yeah that'll work
