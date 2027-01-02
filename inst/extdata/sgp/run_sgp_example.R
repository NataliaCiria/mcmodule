# Run the sheep and goat pox (SGP) introduction-risk example.
#
# Usage (after installing mcmodule):
#   source(system.file("extdata", "sgp", "run_sgp_example.R", package = "mcmodule"))
#
# The script reads the prepared CSV tables from the same folder, evaluates the
# two pathways (live animals and animal products), combines them, and reports
# the baseline and the two surveillance scenarios.

library(mcmodule)
library(dplyr)

# Locate the data folder next to this script when sourced directly,
# otherwise use the installed package path.
sgp_dir <- Sys.getenv("SGP_DATA_DIR", unset = "")
if (!nzchar(sgp_dir)) {
  sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
}
if (!nzchar(sgp_dir) || !dir.exists(sgp_dir)) {
  stop("SGP data folder not found. Install mcmodule or set SGP_DATA_DIR.")
}

data_file <- function(filename) file.path(sgp_dir, filename)

# Uncertainty dimension
ndvar(1001)
set.seed(4321)

## Load input tables ---------------------------------------------------------

imports_by_country_commodity <- read.csv(
  data_file("imports_by_country_commodity.csv"),
  stringsAsFactors = TRUE
)
disease_by_country <- read.csv(
  data_file("disease_by_country.csv"),
  stringsAsFactors = TRUE
)
census_by_country <- read.csv(
  data_file("census_by_country.csv"),
  stringsAsFactors = TRUE
)
other_param <- read.csv(
  data_file("other_param.csv"),
  stringsAsFactors = TRUE
)

# Data keys and node specifications
source(data_file("sgp_data_keys.R"), local = TRUE)
set_data_keys(sgp_data_keys)

sgp_mctable <- read.csv(
  data_file("sgp_mctable.csv"),
  stringsAsFactors = TRUE
)
set_mctable(sgp_mctable)

# Model expressions (inf_origin_exp, animal_entry_exp, products_entry_exp)
source(data_file("sgp_expressions.R"), local = TRUE)

## What-if scenarios ---------------------------------------------------------

baseline_data <- imports_by_country_commodity %>%
  left_join(disease_by_country, by = "country_code") %>%
  left_join(census_by_country, by = c("country_code", "species")) %>%
  bind_cols(other_param) %>%
  # Row order differs from the trade data, exercising key-based alignment
  arrange(n_years_outbreaks) %>%
  mutate(
    scenario_id = "0",
    p_herds_surveillance_min = 0.30,
    p_herds_surveillance_max = 0.50,
    p_animals_inspected_min = 0.25,
    p_animals_inspected_max = 0.35,
    clinical_se_origin_min = 0.55,
    clinical_se_origin_max = 0.65,
    clinical_se_dest_min = 0.55,
    clinical_se_dest_max = 0.70
  )

enhanced_dest_data <- baseline_data %>%
  mutate(
    scenario_id = "Destination surveillance",
    clinical_se_dest_min = 0.85,
    clinical_se_dest_max = 0.95
  )

enhanced_origin_data <- baseline_data %>%
  mutate(
    scenario_id = "Origin surveillance",
    p_herds_surveillance_min = 0.60,
    p_herds_surveillance_max = 0.80,
    p_animals_inspected_min = 0.60,
    p_animals_inspected_max = 0.70,
    clinical_se_origin_min = 0.75,
    clinical_se_origin_max = 0.85
  )

imports_data <- bind_rows(
  baseline_data,
  enhanced_dest_data,
  enhanced_origin_data
)

## Live-animal pathway -------------------------------------------------------

live_animals_exp <- list(
  animal_inf_origin = inf_origin_exp,
  animal_entry = animal_entry_exp
)

live_animals <- eval_module(
  exp = live_animals_exp,
  data = filter(imports_data, pathway == "live_animals")
)
live_animals <- trial_totals(
  mcmodule = live_animals,
  mc_names = "p_entry_animal",
  trials_n = "import_size",
  subsets_p = "p_recent",
  subsets_n = "import_operations"
)

## Animal-products pathway ---------------------------------------------------

animal_products_exp <- list(
  product_inf_origin = inf_origin_exp,
  products_entry = products_entry_exp
)

animal_products <- eval_module(
  exp = animal_products_exp,
  data = filter(imports_data, pathway == "products")
)
animal_products <- trial_totals(
  mcmodule = animal_products,
  mc_names = "p_product_inf_animal",
  trials_n = "import_size",
  subsets_p = "p_infected",
  subsets_n = "import_operations"
)

## Combine pathways ----------------------------------------------------------

live_animals <- add_prefix(live_animals, prefix = "live")
animal_products <- add_prefix(animal_products, prefix = "products")
sgp_imports <- combine_modules(live_animals, animal_products)

sgp_imports <- at_least_one(
  mcmodule = sgp_imports,
  mc_names = c(
    "live_p_entry_animal_set",
    "products_p_product_inf_animal_set"
  ),
  name = "p_entry_total"
)

## Aggregate and compare -----------------------------------------------------

sgp_imports <- agg_variates(
  mcmodule = sgp_imports,
  mc_name = "p_entry_total",
  agg_keys = c("country_code", "scenario_id"),
  name = "p_entry_total_by_country"
)
sgp_imports <- agg_variates(
  mcmodule = sgp_imports,
  mc_name = "p_entry_total",
  agg_keys = c("commodity", "scenario_id"),
  name = "p_entry_total_by_commodity"
)
sgp_imports <- agg_variates(
  mcmodule = sgp_imports,
  mc_name = "p_entry_total",
  agg_keys = "scenario_id",
  name = "p_entry_total_by_scenario"
)

sgp_imports <- mc_compare(
  mcmodule = sgp_imports,
  mc_name = "p_entry_total_by_scenario",
  baseline = "0",
  type = "relative_reduction",
  suffix = "rel_reduction"
)

## Summaries -----------------------------------------------------------------

mc_summary(sgp_imports, "p_entry_total_by_scenario")
mc_summary(sgp_imports, "p_entry_total_by_scenario_rel_reduction")
