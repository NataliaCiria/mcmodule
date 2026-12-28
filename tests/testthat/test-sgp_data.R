suppressMessages({
  test_that("SGP example files are present in extdata", {
    sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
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
    expect_true(all(file.exists(file.path(sgp_dir, expected))))
  })

  test_that("SGP CSV tables have the documented columns and unique keys", {
    sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
    f <- function(x) file.path(sgp_dir, x)

    imports <- read.csv(f("imports_by_country_commodity.csv"),
                        stringsAsFactors = TRUE)
    disease <- read.csv(f("disease_by_country.csv"), stringsAsFactors = TRUE)
    census <- read.csv(f("census_by_country.csv"), stringsAsFactors = TRUE)
    other <- read.csv(f("other_param.csv"), stringsAsFactors = TRUE)
    mctable <- read.csv(f("sgp_mctable.csv"), stringsAsFactors = TRUE)

    # Trade table keys: country_code, species, commodity
    expect_true(all(c("country_code", "species", "commodity", "pathway")
                    %in% names(imports)))
    expect_equal(nrow(imports),
                 nrow(unique(imports[c("country_code", "species", "commodity")])))
    expect_true(all(imports$pathway %in% c("live_animals", "products")))

    # Disease table key: country_code
    expect_true(all(c("country_code", "present", "n_years_info")
                    %in% names(disease)))
    expect_equal(nrow(disease), nrow(unique(disease["country_code"])))

    # Census keys: country_code, species
    expect_true(all(c("country_code", "species", "census_heads",
                      "census_holdings") %in% names(census)))
    expect_equal(nrow(census),
                 nrow(unique(census[c("country_code", "species")])))

    # Single-row parameter table with no keys
    expect_equal(nrow(other), 1L)

    # mcnode specification table
    expect_true(all(c("mcnode", "mc_func", "from_variable",
                      "transformation") %in% names(mctable)))
  })

  test_that("SGP data keys and expressions are valid", {
    sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
    f <- function(x) file.path(sgp_dir, x)

    imports <- read.csv(f("imports_by_country_commodity.csv"),
                        stringsAsFactors = TRUE)
    disease <- read.csv(f("disease_by_country.csv"), stringsAsFactors = TRUE)
    census <- read.csv(f("census_by_country.csv"), stringsAsFactors = TRUE)

    # sgp_data_keys.R builds `cols = names(<table>)`, so the three tables must
    # exist in the environment where the file is sourced
    env <- new.env(parent = globalenv())
    assign("imports_by_country_commodity", imports, envir = env)
    assign("disease_by_country", disease, envir = env)
    assign("census_by_country", census, envir = env)
    sys.source(f("sgp_data_keys.R"), envir = env)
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

    env2 <- new.env(parent = globalenv())
    sys.source(f("sgp_expressions.R"), envir = env2)
    expect_true(all(c("inf_origin_exp", "animal_entry_exp",
                      "products_entry_exp") %in% ls(env2)))
    expect_true(all(vapply(
      list(env2$inf_origin_exp, env2$animal_entry_exp,
           env2$products_entry_exp),
      is.call, logical(1)
    )))
  })

  test_that("SGP example evaluates with a small number of draws", {
    skip_if_not_installed("dplyr")
    sgp_dir <- system.file("extdata", "sgp", package = "mcmodule")
    f <- function(x) file.path(sgp_dir, x)

    imports <- read.csv(f("imports_by_country_commodity.csv"),
                        stringsAsFactors = TRUE)
    disease <- read.csv(f("disease_by_country.csv"), stringsAsFactors = TRUE)
    census <- read.csv(f("census_by_country.csv"), stringsAsFactors = TRUE)
    other <- read.csv(f("other_param.csv"), stringsAsFactors = TRUE)
    mctable <- read.csv(f("sgp_mctable.csv"), stringsAsFactors = TRUE)

    env <- new.env(parent = globalenv())
    sys.source(f("sgp_expressions.R"), envir = env)

    data <- imports %>%
      dplyr::left_join(disease, by = "country_code") %>%
      dplyr::left_join(census, by = c("country_code", "species")) %>%
      dplyr::bind_cols(other) %>%
      dplyr::filter(!is.na(census_heads)) %>%
      dplyr::mutate(
        scenario_id = "0",
        p_herds_surveillance_min = 0.30, p_herds_surveillance_max = 0.50,
        p_animals_inspected_min = 0.25, p_animals_inspected_max = 0.35,
        clinical_se_origin_min = 0.55, clinical_se_origin_max = 0.65,
        clinical_se_dest_min = 0.55, clinical_se_dest_max = 0.70
      )

    keys <- list(
      data = list(cols = names(data),
                  keys = c("country_code", "species", "commodity"))
    )

    old_ndvar <- mc2d::ndvar()
    on.exit(mc2d::ndvar(old_ndvar), add = TRUE)
    mc2d::ndvar(51)

    live_data <- dplyr::filter(data, pathway == "live_animals")

    # Countries with no outbreak records have NA n_years_outbreaks and create_mcnodes()
    # replaces them with 0 and warns, so warnings are muffled here.
    live <- suppressWarnings(eval_module(
      exp = list(animal_inf_origin = env$inf_origin_exp,
                 animal_entry = env$animal_entry_exp),
      data = live_data[seq_len(min(5L, nrow(live_data))), , drop = FALSE],
      mctable = mctable,
      data_keys = keys
    ))
    expect_s3_class(live, "mcmodule")
    expect_true(all(c("p_recent", "p_entry_animal", "import_size")
                    %in% names(live$node_list)))
  })

})
