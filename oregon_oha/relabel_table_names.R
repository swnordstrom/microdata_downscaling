# Script for reformatting table names in the shell.
# This is useful for sorting and matching labels in the model-fitting setup.
# Currently: only doing B01001, B01001A-I
# (do the rest later)

# -------------------------------------------------------------------------
# Setup

# Load packages
library(dplyr)
library(tidyr)
library(purrr)

rm(list = ls())

# ACS tables we want to format:
tab_names = c(
  paste0('B01001', c('', LETTERS[1:9])),
  paste0("B", 18101:18107), "C18108",
  "B27001", paste0("C27001", LETTERS[1:9]),
  "C27007"
)

# Table shell
shell = read.csv('global_inputs/acs_data/ACS20235YR_Table_Shells.txt', sep = '|')

# Declaring some wrapper functions

name_collapser = function(df, k) {
  # Collapses names down the name hierarchy
  # Input df is a data frame with indentation k (root) and larger
  # (implemented with split() such that each df has only one Indent == k)
  # appends the Label at Indent k to the beginning of the Labels at k+1
  if (nrow(df) == 1) {
    # If there's only one row (level with no descendents) do nothing
    df
  } else if(!any(df$Indent == k)) {
    # If we're looking at the head of a data frame and there is no root 
    # with Index k, do nothing
    df
  }
  else {
    # Otherwise, do the appending
    # (could be done more elegantly with recursion but this works for now)
    df %>%
      mutate(
        Label = ifelse(
          Indent == k+1,
          paste0(
            first(Label[Indent == k]),
            ifelse(grepl('\\:$', first(Label[Indent == k])), ' ', ': '),
            Label
          ),
          Label
        )
      )
  }
}

table_recoder = function(df) {
  # Get rid of any levels that occur only once
  # (should only be the `Total:` label... might break)
  df.out = df %>%  
    group_by(Indent) %>%
    filter(n() > 1) %>%
    ungroup()
  
  # Go through each level of hierarchy and do name collapsing
  for (i in 1:(max(df.out$Indent) - 1)) {
    # Could do this more elegantly with recursion... oh well
    df.out = df.out %>%
      mutate(split.grp = cumsum(Indent == i)) %>%
      split(~ split.grp) %>%
      map_df(~ name_collapser(., i)) %>%
      select(-split.grp) %>%
      arrange(Line)
  }
  
  # Combine original data frame with new labels
  merge(
    x = df,
    y = df.out %>% select(Unique.ID, Label.new = Label),
    all = TRUE
  ) %>%
    mutate(Label = ifelse(is.na(Label.new), Label, Label.new)) %>%
    select(-Label.new) %>%
    arrange(Line)
}

# -------------------------------------------------------------------------
# Run re-labeling routine and export

shell_renamed = shell |>
  filter(Table.ID %in% tab_names) |>
  # Select relevant/needed columns
  select(Unique.ID, Table.ID, Line, Indent, Label) |>
  # Split the tables and apply the recoding routine
  split(~ Table.ID) |>
  map_df(table_recoder) |>
  # Merge the table title and universe fields back in
  merge(shell |> distinct(Table.ID, Title, Universe))


write.csv(
  shell_renamed,
  row.names = FALSE,
  file = 'oregon_oha/renamed_tables.csv',
)
