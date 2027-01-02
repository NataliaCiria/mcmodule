suppressMessages({

  sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
  sgp_file <- function(filename) file.path(sgp_dir, filename)
  read_sgp <- function(filename) {
    read.csv(sgp_file(filename), stringsAsFactors = TRUE)
  }

  # Expressions sourced in an isolated environment
  sgp_environment <- function() {
    env <- new.env(parent = globalenv())
    sys.source(sgp_file("sgp_expressions.R"), envir = env)
    env
  }

  # Joined input table for the baseline scenario
  sgp_input_data <- function() {
    imports <- read_sgp("imports_by_country_commodity.csv")
    disease <- read_sgp("disease_by_country.csv")
    census <- read_sgp("census_by_country.csv")
    other <- read_sgp("other_param.csv")

    imports %>%
      dplyr::left_join(disease, by = "country_code") %>%
      dplyr::left_join(census, by = c("country_code", "species")) %>%
      dplyr::bind_cols(other) %>%
      dplyr::mutate(
        scenario_id = "0",
        p_herds_surveillance_min = 0.30, p_herds_surveillance_max = 0.50,
        p_animals_inspected_min = 0.25, p_animals_inspected_max = 0.35,
        clinical_se_origin_min = 0.55, clinical_se_origin_max = 0.65,
        clinical_se_dest_min = 0.55, clinical_se_dest_max = 0.70
      )
  }

  sgp_keys <- function(data) {
    list(data = list(
      cols = names(data),
      keys = c("country_code", "species", "commodity")
    ))
  }

  test_that("SGP example files are present in extdata", {
    expect_true(nzchar(sgp_dir))

    expected <- c(
      "imports_by_country_commodity.csv",
      "disease_by_country.csv",
      "census_by_country.csv",
      "other_param.csv",
      "sgp_mctable.csv",
      "sgp_data_keys.R",
      "sgp_expressions.R",
      "run_sgp_example.R"
    )
    expect_true(all(file.exists(sgp_file(expected))))
  })

  test_that("SGP CSV tables have the documented columns and unique keys", {
    imports <- read_sgp("imports_by_country_commodity.csv")
    disease <- read_sgp("disease_by_country.csv")
    census <- read_sgp("census_by_country.csv")
    other <- read_sgp("other_param.csv")
    mctable <- read_sgp("sgp_mctable.csv")

    # Column sets as documented in ?sgp_data
    expect_setequal(names(imports), c(
      "country_code", "taric", "species", "commodity", "category", "pathway",
      "comtrade_records", "import_unit", "import_qty_mode", "import_qty_max",
      "import_qty_min", "camara_comercio_records", "import_operations_mode",
      "import_operations_max", "import_operations_min"
    ))
    expect_setequal(names(disease), c(
      "country_code", "present", "new_outbreaks", "n_years_outbreaks",
      "n_years_info", "n_border_present", "n_border_years_outbreaks",
      "n_border_years_info", "border_present"
    ))
    expect_setequal(names(census), c(
      "country_code", "species", "census_heads", "census_holdings", "source"
    ))
    expect_setequal(names(other), c(
      "time_det_min", "time_det_mode", "time_det_max",
      "escape_min", "escape_mode", "escape_max",
      "r0_min", "r0_mode", "r0_max",
      "inf_period_min", "inf_period_mode", "inf_period_max",
      "n_herds_pos_min", "n_herds_pos_mode", "n_herds_pos_max",
      "p_animal_survival_min", "p_animal_survival_mode", "p_animal_survival_max",
      "p_contam_product_min", "p_contam_product_mode", "p_contam_product_max",
      "p_contag_product_min", "p_contag_product_mode", "p_contag_product_max",
      "p_elimin_min", "p_elimin_mode", "p_elimin_max",
      "p_virus_survival_min", "p_virus_survival_mode", "p_virus_survival_max",
      "qty_per_animal_mean", "qty_per_animal_sd",
      "p_exposure_min", "p_exposure_mode", "p_exposure_max",
      "p_contam_exposure_min", "p_contam_exposure_max",
      "p_indir_trans_min", "p_indir_trans_max"
    ))
    expect_setequal(names(mctable), c(
      "mcnode", "description", "mc_func", "from_variable", "transformation",
      "sample_space"
    ))

    # Trade table keys: country_code, species, commodity
    expect_equal(nrow(imports),
                 nrow(unique(imports[c("country_code", "species", "commodity")])))
    expect_true(all(imports$pathway %in% c("live_animals", "products")))

    # Disease table key: country_code
    expect_equal(nrow(disease), nrow(unique(disease["country_code"])))

    # Census keys: country_code, species
    expect_equal(nrow(census),
                 nrow(unique(census[c("country_code", "species")])))

    # Single-row parameter table with no keys
    expect_equal(nrow(other), 1L)
  })

  test_that("SGP data keys and expressions are valid", {
    imports <- read_sgp("imports_by_country_commodity.csv")
    disease <- read_sgp("disease_by_country.csv")
    census <- read_sgp("census_by_country.csv")

    # sgp_data_keys.R builds `cols = names(<table>)`, so the three tables must
    # exist in the environment where the file is sourced
    env <- new.env(parent = globalenv())
    assign("imports_by_country_commodity", imports, envir = env)
    assign("disease_by_country", disease, envir = env)
    assign("census_by_country", census, envir = env)
    sys.source(sgp_file("sgp_data_keys.R"), envir = env)
    keys <- env$sgp_data_keys
    expect_true(is.list(keys))
    expect_setequal(names(keys),
                    c("imports_by_country_commodity", "disease_by_country",
                      "census_by_country"))
    expect_equal(keys$disease_by_country$keys, "country_code")
    expect_equal(keys$census_by_country$keys, c("country_code", "species"))
    expect_equal(keys$imports_by_country_commodity$keys,
                 c("country_code", "species", "commodity"))

    # All declared key columns exist in the corresponding tables
    expect_true(all(keys$disease_by_country$keys %in% names(disease)))
    expect_true(all(keys$census_by_country$keys %in% names(census)))
    expect_true(all(keys$imports_by_country_commodity$keys %in% names(imports)))

    env2 <- sgp_environment()
    expect_true(all(c("inf_origin_exp", "animal_entry_exp",
                      "products_entry_exp") %in% ls(env2)))
    expect_true(all(vapply(
      list(env2$inf_origin_exp, env2$animal_entry_exp,
           env2$products_entry_exp),
      is.call, logical(1)
    )))
  })

  test_that("SGP live-animal pathway evaluates", {
    skip_if_not_installed("dplyr")
    env <- sgp_environment()
    data <- sgp_input_data()
    mctable <- read_sgp("sgp_mctable.csv")

    old_ndvar <- mc2d::ndvar()
    on.exit(mc2d::ndvar(old_ndvar), add = TRUE)
    mc2d::ndvar(51)

    live_data <- dplyr::filter(data, pathway == "live_animals")

    live <- eval_module(
      exp = list(
        animal_inf_origin = env$inf_origin_exp,
        animal_entry = env$animal_entry_exp
      ),
      data = live_data,
      mctable = mctable,
      data_keys = sgp_keys(live_data)
    )

    expect_s3_class(live, "mcmodule")
    expect_true(all(c("p_recent", "p_infected", "p_entry_animal",
                      "import_size") %in% names(live$node_list)))

    live <- trial_totals(
      mcmodule = live,
      mc_names = "p_entry_animal",
      trials_n = "import_size",
      subsets_p = "p_recent",
      subsets_n = "import_operations"
    )
    expect_true("p_entry_animal_set" %in% names(live$node_list))
  })

  test_that("SGP animal-products pathway evaluates", {
    skip_if_not_installed("dplyr")
    env <- sgp_environment()
    data <- sgp_input_data()
    mctable <- read_sgp("sgp_mctable.csv")

    old_ndvar <- mc2d::ndvar()
    on.exit(mc2d::ndvar(old_ndvar), add = TRUE)
    mc2d::ndvar(51)

    products_data <- dplyr::filter(data, pathway == "products")

    animal_products <- eval_module(
      exp = list(
        product_inf_origin = env$inf_origin_exp,
        products_entry = env$products_entry_exp
      ),
      data = products_data,
      mctable = mctable,
      data_keys = sgp_keys(products_data)
    )

    expect_s3_class(animal_products, "mcmodule")
    expect_true(all(c("p_infected", "p_entry_product",
                      "p_product_inf_animal", "import_size") %in%
                      names(animal_products$node_list)))

    animal_products <- trial_totals(
      mcmodule = animal_products,
      mc_names = "p_product_inf_animal",
      trials_n = "import_size",
      subsets_p = "p_infected",
      subsets_n = "import_operations"
    )
    expect_true("p_product_inf_animal_set" %in%
                  names(animal_products$node_list))
  })

  test_that("run_sgp_example.R runs the complete example", {
    skip_if_not_installed("dplyr")
    skip_on_cran()

    old_ndvar <- mc2d::ndvar()
    on.exit(mc2d::ndvar(old_ndvar), add = TRUE)

    # Run the shipped script with a small number of draws
    script <- readLines(sgp_file("run_sgp_example.R"))
    script <- sub("ndvar\\(1001\\)", "ndvar(51)", script)
    tmp <- tempfile(fileext = ".R")
    writeLines(script, tmp)
    on.exit(unlink(tmp), add = TRUE)

    env <- new.env(parent = globalenv())
    expect_no_error(suppressMessages(sys.source(tmp, envir = env)))
    expect_true(all(c("sgp_data_keys", "inf_origin_exp",
                      "animal_entry_exp", "products_entry_exp") %in% ls(env)))
    expect_s3_class(env$sgp_imports, "mcmodule")
    expect_true(all(c(
      "p_entry_total",
      "p_entry_total_by_country",
      "p_entry_total_by_commodity",
      "p_entry_total_by_scenario",
      "p_entry_total_by_scenario_rel_reduction"
    ) %in% names(env$sgp_imports$node_list)))
  })

})
