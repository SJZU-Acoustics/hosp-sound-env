# World Bank income groups of the countries in the data (fiscal year 2026).
# Countries not listed are high income.
LOW   <- c("Democratic Republic of Congo","Syria","Rwanda")
LMIC  <- c("India","Egypt","Lebanon","Pakistan","Kenya","Jordan","Bangladesh","Nigeria","Sri Lanka",
           "Philippines","Vietnam","Palestine")
UMIC  <- c("China","Turkey","Brazil","Mexico","Colombia","Iran","Iraq","South Africa","Indonesia","Albania")
map_income <- function(c) dplyr::case_when(c %in% LOW ~ "Low income", c %in% LMIC ~ "Lower middle income",
  c %in% UMIC ~ "Upper middle income", TRUE ~ "High income")
