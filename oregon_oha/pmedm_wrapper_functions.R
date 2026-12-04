# Load packages
library(PMEDMrcpp)
library(dplyr)
library(tidyr)
library(purrr)
library(censusapi)

# --------------------------------------------------------------------------
# Declare functions

#' Wrapper for fitting PMEDM model
#' 
#' @param x is a PUMS matrix, with first four columns
#' for serial number + sporder, pwgtp (weights), and
#' (note: currently ONLY does state+county geography -
#' easy to add in others). All other columns are
#' 0/1s, forming the design matrix, X.
#' @param y is a data frame with ACS tabular constraints
fit_pmedm = function(x, y) {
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

#' Wrapper for extracting allocated weights from PMEDM object
#' 
#' @param fit_obj object returned by PMEDMsolve() (only $p is used)
#' @param serials data frame with serial number + sporder columns
#' @param geog_names vector with subgeography names (used as column names)
extract_allocations = function(fit_obj, serials, geog_names) {
  # Convert to matrix
  matrix(
    fit_obj$p,
    nrow = nrow(serials), ncol = length(geog_names), 
    byrow = TRUE,
    dimnames = list(NULL, geog_names)
  ) |>
    # Convert to a data frame (column names are the geographies)
    as.data.frame() |>
    # make a responder ID column (easier this way than using row names)
    mutate(
      serialno = serials$serialno,
      sporder  = serials$sporder
    ) |>
    # Convert to long form
    pivot_longer(-c(serialno, sporder), names_to = 'geog', values_to = 'p')
}
