# Data keys for the sheep and goat pox example.
#
# Requires the input tables to be loaded as data frames named
# `imports_by_country_commodity`, `disease_by_country` and `census_by_country`
#
# The `keys` are the columns that identify the variates of each table.

sgp_data_keys <- list(
  imports_by_country_commodity = list(
    cols = names(imports_by_country_commodity),
    keys = c("country_code", "species", "commodity")
  ),
  disease_by_country = list(
    cols = names(disease_by_country),
    keys = "country_code"
  ),
  census_by_country = list(
    cols = names(census_by_country),
    keys = c("country_code", "species")
  )
)
