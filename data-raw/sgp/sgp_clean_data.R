# Prepare the sheep and goat pox (SGP) example data for mcmodule
#
# Builds the three country-level input tables shipped in
# `inst/extdata/sgp/` and read by `run_sgp_example.R`:
#
#   imports_by_country_commodity.csv  trade imports of Spanish small-ruminant
#                                     products and live animals, by exporting
#                                     country, species and commodity (2022-2025)
#   disease_by_country.csv            sheep and goat pox status and outbreak
#                                     history, including neighbouring countries
#   census_by_country.csv             sheep and goat census (heads, holdings)
#
# Inputs (raw extracts saved in `data-raw/sgp/`):
#   comtrade_raw.csv        UN Comtrade trade records (2022-2025)
#   camara_comercio_raw.csv Spanish Chamber of Commerce import operations
#   wahis_status_raw.csv    WOAH WAHIS disease status by country and year
#   wahis_outbreaks_raw.csv WOAH WAHIS outbreak reports
#   eurostat_census.csv     Eurostat small-ruminant census
#   fao_sheep_census_2000.csv, fao_goat_census_2000.csv
#                           FAO 2000 World Census of Agriculture, used for
#                           countries not covered by Eurostat
#   country_borders.csv     bordering countries per ISO3 code, generated
#                           from the REST Countries API
#
# Not produced by this script (hand-maintained, in `inst/extdata/sgp/`):
#   other_param.csv       epidemiological parameter distributions
#                         (PERT/normal; EFSA 2014, 2021; ANSES 2017;
#                         Gale et al. 2016; De Vos et al. 2022;
#                         PARAMETRA, Antonopoulos et al. 2025)
#   sgp_mctable.csv       mcnode specification table
#   sgp_data_keys.R       data keys passed to set_data_keys()
#   sgp_expressions.R     quoted model expressions
#   run_sgp_example.R     script that runs the example

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(countries)

import_years <- 2022:2025
raw_dir <- "data-raw/sgp"
out_dir <- "inst/extdata/sgp"

# COMTRADE imports
comtrade_raw <- readr::read_csv(
  file.path(raw_dir, "comtrade_raw.csv"),
  show_col_types = FALSE
)

# Cámara de Comercio imports
camara_comercio_raw <- readr::read_csv(
  file.path(raw_dir, "camara_comercio_raw.csv"),
  show_col_types = FALSE
)

# WAHIS disease status
wahis_status_raw <- readr::read_csv(
  file.path(raw_dir, "wahis_status_raw.csv"),
  show_col_types = FALSE
)

# WAHIS disease outbreaks
wahis_outbreaks_raw <- readr::read_csv(
  file.path(raw_dir, "wahis_outbreaks_raw.csv"),
  show_col_types = FALSE
)

# Eurostat sheep and goat census tables
eurostat_census <- readr::read_csv(
  file.path(raw_dir, "eurostat_census.csv"),
  show_col_types = FALSE
)

## FAO sheep and goat census tables
fao_sheep <- readr::read_csv(
  file.path(raw_dir, "fao_sheep_census_2000.csv"),
  show_col_types = FALSE
) %>%
  dplyr::mutate(species = "sheep")

fao_goat <- readr::read_csv(
  file.path(raw_dir, "fao_goat_census_2000.csv"),
  show_col_types = FALSE
) %>%
  dplyr::mutate(species = "goat")

## Country borders
country_borders <- readr::read_csv(
  file.path(raw_dir, "country_borders.csv"),
  show_col_types = FALSE
)

# Camara de comercio number of operations by partner and species
camara_comercio_by_country_commodity <-
  camara_comercio_raw %>%
  filter(
    year %in% import_years,
    !PAIS == "PAISES Y TERRITORIOS NO DETERMI. INTRACO"
  ) %>%
  mutate(
    # Clarify country names to ISO3 codes, with no fuzzy matching to avoid misclassification
    PAIS = case_when(
      PAIS == "ESTADOS UNIDOS DE AMERICA" ~ "United States",
      PAIS == "BELGICA" ~ "Belgium",
      PAIS == "PAISES BAJOS" ~ "Netherlands",
      PAIS == "REPUBLICA CHECA" ~ "Czech Republic",
      PAIS == "TUNEZ" ~ "Tunisia",
      TRUE ~ PAIS
    ),
    country_code = countries::country_name(
      PAIS,
      to = "ISO3",
      verbose = TRUE,
      fuzzy_match = FALSE
    ),
  ) %>%
  group_by(country_code, taric) %>%
  summarise(
    camara_comercio_records = n(),
    import_operations_mode = median(NUM_OPERACIONES, na.rm = TRUE),
    import_operations_max = max(NUM_OPERACIONES, na.rm = TRUE),
    import_operations_min = min(NUM_OPERACIONES, na.rm = TRUE),
    .groups = "drop"
  )

# COMTRADE by partner and species
comtrade_by_country_commodity <-
  comtrade_raw %>%
  filter(
    year %in% import_years,
    !partner == "Other Europe, nes"
  ) %>%
  mutate(
    country_code = countries::country_name(partner, to = "ISO3"),
    species = dplyr::case_when(
      str_detect(category, regex("sheep", ignore_case = TRUE)) ~ "sheep",
      str_detect(category, regex("goat", ignore_case = TRUE)) ~ "goat",
      TRUE ~ "other"
    ),
    commodity_long = commodity,
    commodity = str_replace_all(category, "_", " ") %>%
      str_to_sentence() %>%
      str_replace(
        regex("^(?!Live)(.+)(\\s+\\w+)$", ignore_case = TRUE),
        "\\1,\\2"
      ),
    pathway = ifelse(
      replace_na(
        str_detect(commodity, regex("live", ignore_case = TRUE)),
        FALSE
      ),
      "live_animals",
      "products"
    )
  ) %>%
  group_by(country_code, taric, species, commodity, category, pathway) %>%
  summarise(
    comtrade_records = n(),
    import_unit = first(qty_unit),
    import_qty_mode = median(qty, na.rm = TRUE),
    import_qty_max = max(qty, na.rm = TRUE),
    import_qty_min = min(qty, na.rm = TRUE),
    .groups = "drop"
  )

# Imports by partner and species
imports_by_country_commodity <-
  comtrade_by_country_commodity %>%
  left_join(
    camara_comercio_by_country_commodity,
    by = c("country_code", "taric")
  ) %>%
  arrange(country_code, desc(import_qty_mode))

## WAHIS disease status by country summary
wahis_status_by_country_all <- wahis_status_raw %>%
  mutate(
    year = as.integer(Year),
    semester = Semester,
    # clarify country names to ISO3 codes, with no fuzzy matching to avoid misclassification
    Country = case_when(
      Country == "Türkiye (Rep. of)" ~ "Turkey",
      Country == "Ceuta" ~ "Ceuta",
      Country == "Melilla" ~ "Melilla",
      Country ==
        "Congo (Dem. Rep. of the)" ~ "Democratic Republic of the Congo",
      Country == "China (People's Rep. of)" ~ "China",
      Country == "Korea (Rep. of)" ~ "South Korea",
      Country == "South Sudan (Rep. of)" ~ "South Sudan",
      Country == "Dominican (Rep.)" ~ "Dominican Republic",
      Country == "Congo (Rep. of the)" ~ "Republic of the Congo",
      Country == "Central African (Rep.)" ~ "Central African Republic",
      Country == "St. Helena" ~ "Saint Helena, Ascension and Tristan da Cunha",
      Country == "Korea (Dem People's Rep. of)" ~ "North Korea",
      Country == "Serbia and Montenegro" ~ "Serbia", # Serbia and Montenegro split in 2006, but WAHIS data doesn't specify which country is which, so we assign all to Serbia
      TRUE ~ Country
    ),
    country_code = countries::country_name(
      Country,
      to = "ISO3",
      verbose = TRUE,
      fuzzy_match = FALSE
    ), #NAs for non-countries wahis territories: Ceuta, Melilla
    disease_status = `Disease status`,
    animal_category = `Animal category`,
    occurrence_code = `Occurence code`
  ) %>%
  filter(!is.na(country_code)) %>% # remove rows with non-country territories (e.g. Ceuta, Melilla) that can't be matched to ISO3 codes
  mutate(
    present = disease_status == "Present",
    absent = disease_status == "Absent",
    info = present | absent
  ) %>%
  group_by(country_code) %>%
  summarise(
    current_occurrence = first(na.omit(occurrence_code[
      year == max(year, na.rm = TRUE)
    ])),
    present = first(na.omit(present[
      year == max(year, na.rm = TRUE)
    ])),

    last_year_present = if (any(present)) {
      max(year[present], na.rm = TRUE)
    } else {
      NA_integer_
    },
    last_year_absent = if (any(absent)) {
      max(year[absent], na.rm = TRUE)
    } else {
      NA_integer_
    },
    last_year_info = if (any(info)) {
      max(year[info], na.rm = TRUE)
    } else {
      NA_integer_
    },

    n_years_present = if (any(present)) length(unique(year[present])) else 0L,
    n_years_absent = if (any(absent)) length(unique(year[absent])) else 0L,
    n_years_info = if (any(info)) length(unique(year[info])) else 0L,

    .groups = "drop"
  )


## Add WAHIS border countries status
wahis_status_by_country <- wahis_status_by_country_all %>%
  filter(country_code %in% imports_by_country_commodity$country_code) %>%
  left_join(country_borders, by = "country_code") %>%
  # work row by row to inspect each country's borders
  rowwise() %>%
  mutate(
    # number of neighbouring countries with disease present
    n_border_present = {
      # if no borders listed or NA is 0
      if (is.na(borders) || borders == "") {
        0L
      } else {
        border_countries <- strsplit(borders, "; ")[[1]]

        sum(
          wahis_status_by_country_all$country_code %in%
            border_countries &
            wahis_status_by_country_all$present,
          na.rm = TRUE
        )
      }
    },
    # Total number of years of info for the border countries
    n_border_years_info = {
      if (is.na(borders) || borders == "") {
        0L
      } else {
        border_countries <- strsplit(borders, "; ")[[1]]

        is_border <- wahis_status_by_country_all$country_code %in%
          border_countries
        sum(wahis_status_by_country_all$n_years_info[is_border], na.rm = TRUE)
      }
    },
    # Total years of outbreaks in border countries
    n_border_years_present = {
      if (is.na(borders) || borders == "") {
        0L
      } else {
        border_countries <- strsplit(borders, "; ")[[1]]

        is_border <- wahis_status_by_country_all$country_code %in%
          border_countries
        sum(
          wahis_status_by_country_all$n_years_present[is_border],
          na.rm = TRUE
        )
      }
    }
  ) %>%
  ungroup()

## WAHIS outbreaks by country summary
wahis_outbreaks_by_country_all <- wahis_outbreaks_raw %>%
  transmute(
    year = as.integer(Year),
    semester = Semester,
    # clarify country names to ISO3 codes, with no fuzzy matching to avoid misclassification
    Country = case_when(
      Country == "Türkiye (Rep. of)" ~ "Turkey",
      Country == "Ceuta" ~ "Ceuta",
      Country == "Melilla" ~ "Melilla",
      Country ==
        "Congo (Dem. Rep. of the)" ~ "Democratic Republic of the Congo",
      Country == "China (People's Rep. of)" ~ "China",
      Country == "Korea (Rep. of)" ~ "South Korea",
      Country == "South Sudan (Rep. of)" ~ "South Sudan",
      Country == "Dominican (Rep.)" ~ "Dominican Republic",
      Country == "Congo (Rep. of the)" ~ "Republic of the Congo",
      Country == "Central African (Rep.)" ~ "Central African Republic",
      Country == "St. Helena" ~ "Saint Helena, Ascension and Tristan da Cunha",
      Country == "Korea (Dem People's Rep. of)" ~ "North Korea",
      Country == "Serbia and Montenegro" ~ "Serbia", # Serbia and Montenegro split in 2006, but WAHIS data doesn't specify which country is which, so we assign all to Serbia
      TRUE ~ Country
    ),
    country_code = countries::country_name(
      Country,
      to = "ISO3",
      verbose = TRUE,
      fuzzy_match = FALSE
    ), #NAs for non-countries wahis territories: Ceuta, Melilla
    animal_category = `Animal Category`,
    new_outbreaks = as.integer(`New outbreaks`),
    susceptible = as.integer(Susceptible),
    cases = as.integer(Cases)
  ) %>%
  group_by(country_code, year) %>%
  summarise(
    new_outbreaks = sum(new_outbreaks, na.rm = TRUE),
    new_outbreaks_year = new_outbreaks > 0
  ) %>%
  group_by(country_code) %>%
  summarise(
    new_outbreaks = sum(new_outbreaks, na.rm = TRUE),
    n_years_outbreaks = sum(new_outbreaks_year, na.rm = TRUE)
  )

wahis_outbreaks_by_country <- wahis_outbreaks_by_country_all %>%
  filter(country_code %in% imports_by_country_commodity$country_code) %>%
  left_join(
    wahis_status_by_country %>% select(country_code, borders),
    by = "country_code"
  ) %>%
  rowwise() %>%
  mutate(
    # Total years of outbreaks in border countries
    n_border_years_outbreaks = {
      if (is.na(borders) || borders == "") {
        0L
      } else {
        border_countries <- strsplit(borders, "; ")[[1]]

        is_border <- wahis_outbreaks_by_country_all$country_code %in%
          border_countries
        sum(
          wahis_outbreaks_by_country_all$n_years_outbreaks[is_border],
          na.rm = TRUE
        )
      }
    }
  ) %>%
  ungroup() %>%
  select(-borders)

## WAHIS by country summary
disease_by_country <- wahis_status_by_country %>%
  left_join(wahis_outbreaks_by_country) %>%
  select(
    country_code,
    present,
    new_outbreaks,
    n_years_outbreaks,
    n_years_info,
    n_border_present,
    n_border_years_outbreaks,
    n_border_years_info
  )%>%
  mutate(border_present = n_border_present > 0)

# NA is 0 outbreaks declared
disease_by_country[is.na(disease_by_country)]<-0

## Census by country FAO
fao_all <- bind_rows(fao_sheep, fao_goat) %>%
  mutate(
    country_code = countries::country_name(country, to = "ISO3")
  ) %>%
  dplyr::select(
    country_code,
    species,
    census_heads = total_heads,
    census_holdings = total_holdings
  )

## Census by country EUROSTAT
eurostat_census <- eurostat_census %>%
  mutate(
    country = ifelse(country == "EL", "Greece", country),
    country_code = countries::country_name(country, to = "ISO3"),
    country = NULL
  )


# Rows from FAO that do NOT appear in Eurostat
fao_only <- fao_all %>%
  dplyr::anti_join(
    eurostat_census,
    by = c("country_code", "species")
  )

# Combine and add source column
census_by_country <- bind_rows(
  fao_only %>% dplyr::mutate(source = "fao"),
  eurostat_census %>% dplyr::mutate(source = "eurostat")
)

## Keep only combinations present in the three tables

# Country--species combinations with census information
census_keys <- census_by_country %>%
  filter(!is.na(census_heads), !is.na(census_holdings)) %>%
  distinct(country_code, species)

# Countries with a disease-status record
disease_keys <- disease_by_country %>%
  filter(!is.na(n_years_info)) %>%
  distinct(country_code)

# Restrict the trade table to combinations that also have census and disease
imports_by_country_commodity <- imports_by_country_commodity %>%
  semi_join(census_keys, by = c("country_code", "species")) %>%
  semi_join(disease_keys, by = "country_code")

census_by_country <- census_by_country %>%
  semi_join(imports_by_country_commodity %>% distinct(country_code, species),
            by = c("country_code", "species"))

disease_by_country <- disease_by_country %>%
  semi_join(imports_by_country_commodity %>% distinct(country_code),
            by = "country_code")

# Export as CSV files
readr::write_csv(
  imports_by_country_commodity,
  file.path(out_dir, "imports_by_country_commodity.csv")
)

readr::write_csv(
  disease_by_country,
  file.path(out_dir, "disease_by_country.csv")
)

readr::write_csv(
  census_by_country,
  file.path(out_dir, "census_by_country.csv")
)
