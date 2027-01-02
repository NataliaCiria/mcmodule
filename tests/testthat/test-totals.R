suppressMessages({
  test_that("at_least_one works", {
    # Create test module
    test_module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3), type = "0", nvariates = 3),
            max = mcdata(c(0.2, 0.3, 0.4), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6, 0.7), type = "0", nvariates = 3),
            max = mcdata(c(0.6, 0.7, 0.8), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        )
      ),
      data = list(
        test_data = data.frame(
          category = c("A", "B", "C"),
          scenario_id = c("0", "0", "0")
        )
      )
    )

    # Test basic functionality
    result <- at_least_one(test_module, c("p_1", "p_2"), name = "p_combined")

    # Check node attributes
    expect_equal(result$node_list$p_combined$type, "total")
    expect_equal(result$node_list$p_combined$param, c("p_1", "p_2"))
    expect_identical(
      result$node_list$p_combined$description,
      "Probability at least one of p_1, p_2 (assuming independence)"
    )

    # Test error on missing nodes
    expect_error(at_least_one(test_module, c("p_1", "missing")), "not found")
  })

  test_that("at_least_one match works", {
    # Create test module
    test_module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3), type = "0", nvariates = 3),
            max = mcdata(c(0.2, 0.3, 0.4), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6, 0.7), type = "0", nvariates = 3),
            max = mcdata(c(0.6, 0.7, 0.8), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "data_y",
          keys = c("category")
        )
      ),
      data = list(
        data_x = data.frame(
          category = c("A", "B", "C"),
          scenario_id = c("0", "0", "0")
        ),
        data_y = data.frame(
          category = c("B", "B", "B"),
          scenario_id = c("0", "1", "2")
        )
      )
    )

    # Test basic functionality
    result <- at_least_one(test_module, c("p_1", "p_2"), name = "p_combined")

    # Check node attributes
    expect_equal(result$node_list$p_combined$type, "total")
    expect_equal(result$node_list$p_combined$param, c("p_1", "p_2"))

    # Verify expected keys_xy
    expect_equal(
      result$node_list$p_combined$summary$category,
      c("A", "B", "C", "B", "B")
    )

    # Test error on missing nodes
    expect_error(at_least_one(test_module, c("p_1", "missing")), "not found")
  })

  test_that("at_least_one works with two from_sample_design nodes", {
    # Create test module with from_sample_design nodes
    sample_design <- data.frame(
      input_a = c(0.1, 0.2, 0.3),
      stringsAsFactors = FALSE
    )

    sample_module <- eval_module(
      exp = list(
        sample = quote({
          result_a <- input_a
          result_b <- input_a + 2
        })
      ),
      data = data.frame(),
      sample_design = sample_design
    )

    # Test basic functionality
    result <- at_least_one(
      sample_module,
      c("result_a", "result_b"),
      name = "p_combined"
    )

    # Check node attributes
    expect_equal(result$node_list$p_combined$type, "total")
    expect_equal(result$node_list$p_combined$param, c("result_a", "result_b"))
    expect_equal(result$node_list$p_combined$from_sample_design, TRUE)
  })

  test_that("generate_all_name works", {
    # Basic functionality
    expect_equal(generate_all_name(c("test_a", "test_b")), "test_all")
    expect_equal(
      generate_all_name(c(
        "good_special_a",
        "good_special_b",
        "good_special_top"
      )),
      "good_special_all"
    )

    # Error cases
    expect_error(
      generate_all_name(c("good_special_a", "bad_special_b")),
      "Input strings do not share a common prefix"
    )
    expect_error(
      generate_all_name(c("test_a", "test_all")),
      "One of the mc_names already contains '_all' suffix"
    )
    expect_error(
      generate_all_name(character(0)),
      "mc_names must contain at least one node name"
    )
  })

  test_that("agg_variates works correctly", {
    # Create test data
    test_module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3), type = "0", nvariates = 3),
            max = mcdata(c(0.2, 0.3, 0.4), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6, 0.7), type = "0", nvariates = 3),
            max = mcdata(c(0.6, 0.7, 0.8), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        )
      ),
      data = list(
        test_data = data.frame(
          category = c("A", "B", "C"),
          scenario_id = c("0", "0", "0")
        )
      )
    )

    # Test default agg
    result <- agg_variates(test_module, "p_1")

    expect_equal(
      result$node_list[["p_1_agg"]]$description,
      "Combined probability assuming independence by: scenario_id"
    )

    # Test aggregation methods
    result_sum <- agg_variates(test_module, "p_1", agg_func = "sum")
    expect_equal(
      result_sum$node_list[["p_1_agg"]]$description,
      "Sum by: scenario_id"
    )

    result_avg <- agg_variates(test_module, "p_1", agg_func = "avg")
    expect_equal(
      result_avg$node_list[["p_1_agg"]]$description,
      "Average value by: scenario_id"
    )

    # Test error handling
    expect_error(agg_variates(test_module, "test_node", agg_func = "invalid"))
    expect_error(agg_variates(test_module, "nonexistent_node"))
  })

  # Helper function to setup the test module
  setup_test_mcmodule <- function() {
    # Test module with mock data including:
    # - p_1_x and p_1_y: Two probability nodes with uniform distribution
    # - p_2: Another probability node for subset calculations
    # - times_n: Number of trials for each category/scenario combination
    mcmodule <- list(
      node_list = list(
        p_1_x = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3, 0.5), type = "0", nvariates = 4),
            max = mcdata(c(0.2, 0.3, 0.4, 0.6), type = "0", nvariates = 4),
            nvariates = 4
          ),
          data_name = "test_data",
          keys = c("category", "scenario_id")
        ),
        p_1_y = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.8, 0.7, 0.6, 0.5), type = "0", nvariates = 4),
            max = mcdata(c(0.9, 0.8, 0.7, 0.6), type = "0", nvariates = 4),
            nvariates = 4
          ),
          data_name = "test_data",
          keys = c("category", "scenario_id")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6, 0.7, 0.8), type = "0", nvariates = 4),
            max = mcdata(c(0.6, 0.7, 0.8, 0.9), type = "0", nvariates = 4),
            nvariates = 4
          ),
          data_name = "test_data",
          keys = c("category", "scenario_id")
        ),
        times_n = list(
          mcnode = mcdata(c(3, 4, 5, 6), type = "0", nvariates = 4),
          data_name = "test_data",
          keys = c("category", "scenario_id")
        )
      ),
      # Test data frame with categories A/B and scenarios 0/1
      data = list(
        test_data = data.frame(
          category = c("A", "B", "A", "B"),
          scenario_id = c("0", "0", "1", "1"),
          times_n = c(3, 4, 5, 6),
          sites_n_min = c(2, 2, 2, 2),
          sites_n_max = c(2, 3, 4, 5)
        )
      )
    )

    # Setup the test mctable
    test_mctable <- data.frame(
      mcnode = c("times_n", "sites_n"),
      description = c("Number of trials", "Number of sites"),
      mc_func = c("runif", "runif"),
      from_variable = c(NA, NA),
      transformation = c(NA, NA),
      sample_space = c("min = 1, max = 10", "min = 2, max = 5")
    )
    set_mctable(test_mctable)

    return(mcmodule)
  }

  test_that("trial_totals basic functionality works", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Basic trial_totals with two probability nodes
    result <- trial_totals(
      mcmodule = test_module,
      mc_names = c("p_1_x", "p_1_y"),
      trials_n = "times_n"
    )

    expect_true("p_1_all_set" %in% names(result$node_list))
    expect_true(is.null(result$node_list$sites_n))
    expect_true(is.null(result$node_list$sites_p))

    reset_mctable()
  })

  test_that("trial_totals works with subset probabilities", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Add sites_n as subset probability (multilevel: hierarchical_p)
    result <- trial_totals(
      test_module,
      mc_names = c("p_1_x", "p_1_y"),
      trials_n = "times_n",
      subsets_p = "p_2"
    )
    expect_true("p_1_all_set" %in% names(result$node_list))
    expect_true(is.null(result$node_list$sites_n))

    reset_mctable()
  })

  test_that("trial_totals works with both subset types", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Test with single probability node and both subset types
    result <- trial_totals(
      test_module,
      mc_names = "p_1_x",
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2"
    )

    expect_true("p_1_x_set" %in% names(result$node_list))

    reset_mctable()
  })

  test_that("trial_totals handles custom level suffixes", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Test with custom level suffix
    result <- trial_totals(
      test_module,
      mc_names = "p_1_x",
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      level_suffix = c(
        trial = "singletime",
        subset = "singlesite",
        set = "allsites"
      )
    )

    expect_true("p_1_x_singletime" %in% names(result$node_list))

    # Test with partial custom level suffix
    result <- trial_totals(
      test_module,
      mc_names = "p_1_x",
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      level_suffix = c(set = "allsites")
    )

    expect_true("p_1_x_trial" %in% names(result$node_list))

    reset_mctable()
  })

  test_that("trial_totals handles scenario aggregation", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Test with custom suffix and scenario_id aggregation
    result <- trial_totals(
      test_module,
      mc_names = c("p_1_x"),
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      agg_keys = "scenario_id",
      agg_suffix = "site"
    )
    expect_true("p_1_x_site_set" %in% names(result$node_list))

    # Test aggregation with multiple probability nodes
    result <- trial_totals(
      test_module,
      mc_names = c("p_1_x", "p_1_y"),
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      agg_keys = "scenario_id",
    )

    expect_true("p_1_all_hag_set" %in% names(result$node_list))
    expect_equal(dim(result$node_list$p_1_all$mcnode), c(1001, 1, 4))
    expect_equal(dim(result$node_list$p_1_all_hag_set$mcnode), c(1001, 1, 2))
    expect_equal(as.numeric(result$node_list$times_n_hag$mcnode), c(7, 11))

    reset_mctable()
  })

  test_that("trial_totals works with custom name parameter", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Test aggregation with multiple probability nodes when name is provided
    result <- trial_totals(
      test_module,
      mc_names = c("p_1_x", "p_1_y"),
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      agg_keys = "scenario_id",
      name = "p_total"
    )

    expect_true("p_1_x_hag_set" %in% names(result$node_list))
    expect_true("p_total_hag" %in% names(result$node_list))
    expect_true("p_total" %in% names(result$node_list))

    expect_equal(dim(result$node_list$p_total$mcnode), c(1001, 1, 4))
    expect_equal(dim(result$node_list$p_total_hag$mcnode), c(1001, 1, 2))

    reset_mctable()
  })

  test_that("trial_totals keeps variates when requested", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Test with keep_variates option
    result <- trial_totals(
      test_module,
      mc_names = c("p_1_x", "p_1_y"),
      trials_n = "times_n",
      subsets_n = "sites_n",
      subsets_p = "p_2",
      agg_keys = "scenario_id",
      keep_variates = TRUE
    )

    expect_equal(dim(result$node_list$p_1_all_hag_set$mcnode), c(1001, 1, 4))
    expect_true(result$node_list$p_2_hag$keep_variates)

    reset_mctable()
  })

  test_that("trial_totals handles error cases", {
    # Create a test module with mock data
    test_module <- setup_test_mcmodule()

    # Expect error: node not found in mcmodule
    expect_error(
      {
        result <- trial_totals(
          test_module,
          mc_names = c("p_1_x", "nonexistent_node"),
          trials_n = "times_n"
        )
      },
      "nonexistent_node not found in test_module"
    )

    # Expect error: node not found in mctable
    expect_error(
      {
        result <- trial_totals(
          test_module,
          mc_names = c("p_1_x", "p_1_y"),
          trials_n = "nonexistent_node"
        )
      },
      "nonexistent_node not found in mctable"
    )

    reset_mctable()
  })

  local({
    # Helpers are local to this block, avoiding global test-state changes.
    make_grouped_module <- function(order = seq_len(5L)) {
      data <- data.frame(
        scenario_id = rep("0", 5L),
        mov_id = c("m1", "m1", "m1", "m2", "m2"),
        health_id = c("h1", "h1", "h2", "h3", "h3"),
        animal_category = c("calf", "cow", "calf", "calf", "cow"),
        p_a = c(0.1, 0.2, 0.3, 0.4, 0.5),
        p_b = c(0.02, 0.04, 0.06, 0.08, 0.10),
        animals_n = c(3, 5, 2, 4, 1),
        herds_n = rep(1, 5L),
        herd_p = c(0.25, 0.25, 0.35, 0.45, 0.45),
        stringsAsFactors = FALSE
      )
      data <- data[order, , drop = FALSE]
      rownames(data) <- NULL

      keys <- c("scenario_id", "mov_id", "health_id", "animal_category")
      inputs <- c("p_a", "p_b", "animals_n", "herds_n", "herd_p")

      nodes <- lapply(inputs, function(input) {
        list(
          mcnode = mc2d::mcdata(
            data[[input]],
            type = "0",
            nvariates = nrow(data)
          ),
          data_name = "animals",
          keys = keys,
          type = "in_node"
        )
      })
      names(nodes) <- inputs

      list(node_list = nodes, data = list(animals = data))
    }

    grouped_trial_totals <- function(module, combine_prob = TRUE,
                                     keep_variates = FALSE) {
      suppressMessages(trial_totals(
        mcmodule = module,
        mc_names = c("p_a", "p_b"),
        trials_n = "animals_n",
        subsets_n = "herds_n",
        subsets_p = "herd_p",
        combine_prob = combine_prob,
        agg_keys = c("scenario_id", "mov_id", "health_id"),
        keep_variates = keep_variates,
        level_suffix = c(
          trial = "oneanimal",
          subset = "oneherd",
          set = "allherds"
        ),
        mctable = data.frame(mcnode = character()),
        sample_design = NULL
      ))
    }

    without_rownames <- function(data) {
      rownames(data) <- NULL
      data
    }

    test_that("trial_totals preserves aggregation metadata and derived key alignment", {
      module <- make_grouped_module()
      agg_keys <- c("scenario_id", "mov_id", "health_id")
      original_keys <- module$node_list$p_a$keys

      for (combine_prob in c(TRUE, FALSE)) {
        for (keep_variates in c(FALSE, TRUE)) {
          result <- grouped_trial_totals(
            module,
            combine_prob = combine_prob,
            keep_variates = keep_variates
          )

          derived <- names(Filter(
            function(node) !is.null(node$total_type),
            result$node_list
          ))

          # Per input: trial probability, subset probability/count,
          # and set probability/count. Combination adds a third input.
          expect_length(derived, if (combine_prob) 15L else 10L)

          expected_keys <- if (keep_variates) {
            module$data$animals[original_keys]
          } else {
            unique(module$data$animals[agg_keys])
          }
          expected_keys <- without_rownames(expected_keys)

          for (name in derived) {
            node <- result$node_list[[name]]
            info <- paste(
              name,
              "combine_prob =", combine_prob,
              "keep_variates =", keep_variates
            )

            expect_identical(node$agg_keys, agg_keys, info = info)
            expect_identical(node$keep_variates, keep_variates, info = info)
            expect_equal(
              dim(node$mcnode)[3],
              nrow(expected_keys),
              info = info
            )
            expect_equal(
              nrow(node$summary),
              nrow(expected_keys),
              info = info
            )
            expect_equal(
              without_rownames(mc_keys(result, name)),
              expected_keys,
              info = info
            )
          }
        }
      }
    })

    test_that("trial_totals aggregated descendants can be reaggregated", {
      # First appearance order is h3, h1, h2, rather than sorted herd order.
      module <- make_grouped_module(c(4L, 1L, 3L, 5L, 2L))
      result <- grouped_trial_totals(module)
      herd_name <- "p_all_hag_allherds"
      data <- module$data$animals

      herd_keys <- without_rownames(unique(
        data[c("scenario_id", "mov_id", "health_id")]
      ))

      # Independent numeric reference using base R, not agg_variates().
      expected_herd <- vapply(seq_len(nrow(herd_keys)), function(i) {
        rows <- data$scenario_id == herd_keys$scenario_id[i] &
          data$mov_id == herd_keys$mov_id[i] &
          data$health_id == herd_keys$health_id[i]

        p_combined <- 1 - (1 - data$p_a[rows]) * (1 - data$p_b[rows])
        p_group <- 1 - prod(1 - p_combined)

        1 - (1 - mean(data$herd_p[rows]) *
               (1 - (1 - p_group)^sum(data$animals_n[rows])))^
          mean(data$herds_n[rows])
      }, numeric(1))

      expect_equal(
        as.numeric(result$node_list[[herd_name]]$mcnode),
        expected_herd
      )
      expect_equal(
        without_rownames(mc_keys(result, herd_name)),
        herd_keys
      )

      movement_keys <- c("scenario_id", "mov_id")
      expected_keys <- without_rownames(unique(herd_keys[movement_keys]))

      expected_movement <- vapply(seq_len(nrow(expected_keys)), function(i) {
        rows <- herd_keys$scenario_id == expected_keys$scenario_id[i] &
          herd_keys$mov_id == expected_keys$mov_id[i]
        1 - prod(1 - expected_herd[rows])
      }, numeric(1))

      result <- suppressMessages(agg_variates(
        mcmodule = result,
        mc_name = herd_name,
        agg_keys = movement_keys,
        agg_suffix = "mov"
      ))

      movement_name <- paste0(herd_name, "_mov")
      node <- result$node_list[[movement_name]]

      expect_s3_class(node$mcnode, "mcnode")
      expect_equal(dim(node$mcnode)[3], 2L)
      expect_equal(as.numeric(node$mcnode), expected_movement)
      expect_equal(
        without_rownames(mc_keys(result, movement_name)),
        expected_keys
      )
    })
  })

  test_that("trial_totals works with sampling design", {
    # Create a test module with mock data
    X <- mctable_sobol_matrices(imports_mctable, N = 1000)
    sd_module <- eval_module(
      exp = imports_exp,
      data = NULL,
      sample_design = X,
      mctable = imports_mctable
    )
    result <- trial_totals(
      mcmodule = sd_module,
      mc_names = c("no_detect"),
      trials_n = "animals_n",
      subsets_n = "farms_n",
      subsets_p = "h_prev",
      sample_design = X,
      mctable = imports_mctable
    )
    expect_true("no_detect_set" %in% names(result$node_list))
    expect_true(result$node_list$no_detect_subset_n$from_sample_design)
  })

  test_that(
    "trial_totals flags set totals from the global sample design when subsets_p is NULL",
    {
      X <- data.frame(
        p_input = c(0.1, 0.2, 0.3),
        n_input = c(1, 2, 3),
        p_other_input = c(0.2, 0.3, 0.4)
      )

      run_test <- function() {
        previous_design <- set_sample_design()
        on.exit({
          if (is.null(previous_design)) {
            reset_sample_design()
          } else {
            set_sample_design(previous_design)
          }
        }, add = TRUE)

        set_sample_design(X)

        module <- eval_module(
          exp = list(
            example = quote({
              p_event <- p_input
              n_trials <- n_input
              p_other <- p_other_input
            })
          ),
          data = NULL,
          mctable = NULL
        )

        totals <- trial_totals(
          mcmodule = module,
          mc_names = "p_event",
          trials_n = "n_trials",
          subsets_p = NULL,
          mctable = NULL,
          summary = FALSE
        )

        expect_true(
          isTRUE(totals$node_list$p_event_set$from_sample_design)
        )

        combined <- NULL
        expect_no_error({
          combined <- at_least_one(
            mcmodule = totals,
            mc_names = c("p_event_set", "p_other"),
            name = "p_any",
            summary = FALSE
          )
        })
        expect_true(isTRUE(combined$node_list$p_any$from_sample_design))
      }

      run_test()
    }
  )

  test_that("trial_totals creates fixed nodes from mctable sample_space when data is NULL", {
    sample_design <- data.frame(p_input = c(0.1, 0.2, 0.3))
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 10, max = 20"),
      stringsAsFactors = FALSE
    )

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    expect_message(
      totals <- trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE
      ),
      "not found in sample_design; using fixed value 15"
    )

    n_node <- totals$node_list$n_trials
    expect_true(isTRUE(n_node$from_sample_design))
    expect_true(isTRUE(n_node$from_sample_design_fixed))
    expect_identical(n_node$type, "in_node")
    expect_equal(as.numeric(n_node$mcnode), rep(15, 3))
    expect_equal(dim(n_node$mcnode), dim(module$node_list$p_event$mcnode))

    # Set-level totals are computed and flagged as sample design
    expect_true("p_event_set" %in% names(totals$node_list))
    expect_true(isTRUE(totals$node_list$p_event_set$from_sample_design))
    expect_equal(
      as.numeric(totals$node_list$p_event_set$mcnode),
      1 - (1 - c(0.1, 0.2, 0.3))^15
    )
  })

  test_that("trial_totals applies mctable transformation to fixed fallback nodes", {
    sample_design <- data.frame(p_input = c(0.1, 0.2, 0.3))
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 10, max = 20"),
      transformation = c(NA, "round(value * 2)"),
      stringsAsFactors = FALSE
    )

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    expect_message(
      totals <- trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE
      ),
      "using fixed value 30"
    )

    expect_equal(as.numeric(totals$node_list$n_trials$mcnode), rep(30, 3))
  })

  test_that("trial_totals errors when a fallback node has no numeric sample_space bounds", {
    sample_design <- data.frame(p_input = c(0.1, 0.2, 0.3))
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", NA),
      stringsAsFactors = FALSE
    )

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    expect_error(
      trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE
      ),
      "has no numeric bounds"
    )
  })

  test_that("trial_totals works end-to-end with inputs dropped by mctable_bounds() (drop_constant = TRUE by default)", {
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 12, max = 12"),
      stringsAsFactors = FALSE
    )

    b <- suppressMessages(mctable_bounds(mctable))
    expect_equal(b$factors, "p_input")
    expect_equal(b$dropped, "n_trials")

    # Simple design built from the remaining bounds (no sensitivity dependency)
    sample_design <- data.frame(
      p_input = seq(b$binf[[1]], b$bsup[[1]], length.out = 3)
    )
    expect_false("n_trials" %in% names(sample_design))

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    totals <- suppressMessages(
      trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE
      )
    )

    expect_true(isTRUE(totals$node_list$n_trials$from_sample_design_fixed))
    expect_equal(as.numeric(totals$node_list$n_trials$mcnode), rep(12, 3))
    expect_equal(
      as.numeric(totals$node_list$p_event_set$mcnode),
      1 - (1 - c(0, 0.5, 1))^12
    )
  })

  test_that("at_least_one naming options work", {
    # Setup module
    module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2), type = "0", nvariates = 2),
            max = mcdata(c(0.2, 0.3), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6), type = "0", nvariates = 2),
            max = mcdata(c(0.6, 0.7), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        )
      ),
      data = list(
        data_x = data.frame(
          category = c("A", "B"),
          scenario_id = c("0", "0")
        )
      )
    )

    # Default name
    mod1 <- at_least_one(module, c("p_1", "p_2"))
    expect_true("p_all" %in% names(mod1$node_list))

    # Custom name
    mod2 <- at_least_one(module, c("p_1", "p_2"), name = "custom_comb")
    expect_true("custom_comb" %in% names(mod2$node_list))

    # Custom all_suffix
    mod3 <- at_least_one(module, c("p_1", "p_2"), all_suffix = "combo")
    expect_true("p_combo" %in% names(mod3$node_list))

    # Custom prefix
    mod4 <- at_least_one(module, c("p_1", "p_2"), prefix = "pre")
    expect_equal(mod4$node_list[["pre_p_all"]]$prefix, "pre")

    # Error on missing or empty node input
    expect_error(at_least_one(module, c("p_1", "missing")), "not found")
    expect_error(
      at_least_one(module, character(0)),
      "mc_names must contain at least one node name"
    )
  })

  test_that("generate_all_name works with suffix and errors", {
    expect_equal(generate_all_name(c("test_a", "test_b")), "test_all")
    expect_equal(
      generate_all_name(c("foo_a", "foo_b"), all_suffix = "group"),
      "foo_group"
    )
    expect_error(generate_all_name(c("foo_a", "bar_b")), "common prefix")
    expect_error(
      generate_all_name(c("foo_all", "foo_b")),
      "contains '_all' suffix"
    )
  })

  test_that("agg_variates naming options work", {
    module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2), type = "0", nvariates = 2),
            max = mcdata(c(0.2, 0.3), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        )
      ),
      data = list(
        data_x = data.frame(
          category = c("A", "B"),
          scenario_id = c("0", "0")
        )
      )
    )

    # Default agg name
    mod1 <- agg_variates(module, "p_1")
    expect_true("p_1_agg" %in% names(mod1$node_list))

    # Custom name
    mod2 <- agg_variates(module, "p_1", name = "custom_agg")
    expect_true("custom_agg" %in% names(mod2$node_list))

    # Custom agg_suffix
    mod3 <- agg_variates(module, "p_1", agg_suffix = "sum")
    expect_true("p_1_sum" %in% names(mod3$node_list))

    # Custom prefix
    mod4 <- agg_variates(module, "p_1", prefix = "pre")
    expect_true("pre_p_1_agg" %in% names(mod4$node_list))
    expect_false("pre__p_1_agg" %in% names(mod4$node_list))
    expect_equal(mod4$node_list[["pre_p_1_agg"]]$prefix, "pre")

    # Error for invalid agg_func
    expect_error(
      agg_variates(module, "p_1", agg_func = "invalid"),
      "`agg_func` must be NULL, a function"
    )

    # Error for missing node
    expect_error(agg_variates(module, "missing"), "not found")
  })

  test_that("trial_totals naming options work", {
    module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2), type = "0", nvariates = 2),
            max = mcdata(c(0.2, 0.3), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.4, 0.5), type = "0", nvariates = 2),
            max = mcdata(c(0.6, 0.7), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        times_n = list(
          mcnode = mcdata(c(3, 4), type = "0", nvariates = 2),
          data_name = "data_x",
          keys = c("category")
        )
      ),
      data = list(
        data_x = data.frame(
          category = c("A", "B"),
          scenario_id = c("0", "0"),
          times_n = c(3, 4)
        )
      )
    )

    # Default trial_totals
    mod1 <- trial_totals(module, mc_names = "p_1", trials_n = "times_n")
    expect_true("p_1_set" %in% names(mod1$node_list))

    # Custom name
    mod2 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      name = "custom_trial"
    )
    expect_true("custom_trial_set" %in% names(mod2$node_list))

    # Custom agg_suffix - no agg_keys
    mod3 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      agg_suffix = "aggx"
    )
    expect_true("p_1_set" %in% names(mod3$node_list))

    # Custom agg_suffix - agg_keys
    mod4 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      agg_suffix = "aggx",
      agg_keys = "category"
    )
    expect_true("p_1_aggx_set" %in% names(mod4$node_list))

    # Custom all_suffix
    mod5 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      all_suffix = "tot"
    )
    expect_true("p_1_set" %in% names(mod5$node_list))

    mod5 <- trial_totals(
      module,
      mc_names = c("p_1", "p_2"),
      trials_n = "times_n",
      all_suffix = "tot"
    )
    expect_true("p_tot_set" %in% names(mod5$node_list))

    # Custom prefix
    mod6 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      prefix = "pre"
    )
    expect_true("pre_p_1_set" %in% names(mod6$node_list))

    # Custom all options
    mod7 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      name = "custom",
      agg_suffix = "aggx",
      all_suffix = "tot",
      prefix = "pre"
    )
    expect_true("pre_custom_set_n" %in% names(mod7$node_list))

    # Custom name with agg_keys
    mod8 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      name = "custom_trial",
      agg_suffix = "hag",
      agg_keys = "category"
    )

    expect_true("custom_trial_hag_set" %in% names(mod8$node_list))

    # Custom name with agg_keys but no agg_suffix
    mod9 <- trial_totals(
      module,
      mc_names = "p_1",
      trials_n = "times_n",
      name = "custom_trial",
      agg_suffix = "",
      agg_keys = "category"
    )

    expect_true("custom_trial_set" %in% names(mod9$node_list))

    # Error for missing or empty node input
    expect_error(
      trial_totals(module, mc_names = "missing", trials_n = "times_n"),
      "not found"
    )
    expect_error(
      trial_totals(module, mc_names = character(0), trials_n = "times_n"),
      "mc_names must contain at least one node name"
    )
  })

  test_that("at_least_one match works with agg mcnodes", {
    # Aggregated input module for at_least_one alignment tests (#113).
    make_agg_module <- function(order = seq_len(5L), keep_variates = FALSE) {
      data <- data.frame(
        scenario_id = rep("0", 5L),
        mov_id = c("m1", "m1", "m1", "m2", "m2"),
        health_id = c("h1", "h1", "h2", "h3", "h3"),
        animal_category = c("calf", "cow", "calf", "calf", "cow"),
        p_a = c(0.1, 0.2, 0.3, 0.4, 0.5),
        p_b = c(0.02, 0.04, 0.06, 0.08, 0.10),
        p_c = c(0.01, 0.02, 0.03, 0.04, 0.05),
        stringsAsFactors = FALSE
      )
      data <- data[order, , drop = FALSE]
      rownames(data) <- NULL

      keys <- c("scenario_id", "mov_id", "health_id", "animal_category")
      inputs <- c("p_a", "p_b", "p_c")
      nodes <- lapply(inputs, function(input) {
        list(
          mcnode = mc2d::mcdata(
            data[[input]],
            type = "0",
            nvariates = nrow(data)
          ),
          data_name = "animals",
          keys = keys,
          type = "in_node"
        )
      })
      names(nodes) <- inputs

      module <- list(node_list = nodes, data = list(animals = data))
      for (input in inputs) {
        module <- agg_variates(
          mcmodule = module,
          mc_name = input,
          agg_keys = c("scenario_id", "mov_id", "health_id"),
          agg_suffix = "hag",
          keep_variates = keep_variates
        )
      }
      module
    }

    # Independent reference (base R, not agg_variates()): one combined
    # probability per herd group, in first-appearance order.
    group_reference <- function(module, node_name) {
      data <- module$data$animals
      key_tab <- unique(data[c("scenario_id", "mov_id", "health_id")])
      vapply(seq_len(nrow(key_tab)), function(i) {
        rows <- data$scenario_id == key_tab$scenario_id[i] &
          data$mov_id == key_tab$mov_id[i] &
          data$health_id == key_tab$health_id[i]
        1 - prod(1 - data[[node_name]][rows])
      }, numeric(1))
    }

    test_that("at_least_one combines aligned aggregated nodes (#113)", {
      agg_keys <- c("scenario_id", "mov_id", "health_id")

      # Default and shuffled row order: first-appearance group order differs.
      for (order in list(seq_len(5L), c(4L, 1L, 3L, 5L, 2L))) {
        module <- make_agg_module(order)
        expected_keys <- unique(module$data$animals[agg_keys])
        expected <- 1 - (1 - group_reference(module, "p_a")) *
          (1 - group_reference(module, "p_b")) *
          (1 - group_reference(module, "p_c"))

        result <- at_least_one(
          module,
          c("p_a_hag", "p_b_hag", "p_c_hag"),
          name = "p_any"
        )
        node <- result$node_list$p_any

        expect_s3_class(node$mcnode, "mcnode")
        expect_identical(node$type, "total")
        expect_setequal(node$param, c("p_a_hag", "p_b_hag", "p_c_hag"))
        expect_identical(node$agg_keys, agg_keys)
        expect_equal(dim(node$mcnode)[3], nrow(expected_keys))
        expect_equal(nrow(node$summary), nrow(expected_keys))
        expect_equal(nrow(mc_keys(result, "p_any")), nrow(expected_keys))
        expect_equal(as.numeric(node$mcnode), expected)
      }
    })

    test_that("at_least_one combines keep_variates aggregated nodes (#113)", {
      module <- make_agg_module(keep_variates = TRUE)
      data <- module$data$animals

      result <- at_least_one(
        module,
        c("p_a_hag", "p_b_hag", "p_c_hag"),
        name = "p_any"
      )
      node <- result$node_list$p_any

      expect_equal(dim(node$mcnode)[3], nrow(data))
      expect_equal(nrow(node$summary), nrow(data))
      expect_true(isTRUE(node$keep_variates))

      # Each original variate carries its group's combined probability.
      key_tab <- unique(data[c("scenario_id", "mov_id", "health_id")])
      group_id <- function(d) paste(d$scenario_id, d$mov_id, d$health_id)
      grp_index <- match(group_id(data), group_id(key_tab))

      group_p <- 1 - (1 - group_reference(module, "p_a")) *
        (1 - group_reference(module, "p_b")) *
        (1 - group_reference(module, "p_c"))
      expect_equal(as.numeric(node$mcnode), group_p[grp_index])
    })

    test_that("at_least_one handles single and unaligned aggregated nodes (#113)", {
      module <- make_agg_module()

      result <- at_least_one(module, "p_a_hag", name = "p_only")
      expect_equal(
        as.numeric(result$node_list$p_only$mcnode),
        as.numeric(module$node_list$p_a_hag$mcnode)
      )

      # Aggregate p_a by a different key set -> different complete key table.
      unaligned <- agg_variates(
        mcmodule = module,
        mc_name = "p_a",
        agg_keys = c("scenario_id", "mov_id")
      )
      expect_error(
        at_least_one(unaligned, c("p_a_hag", "p_b_hag", "p_a_agg")),
        "exactly two mc_nodes"
      )
    })
  })

  test_that("totals work with mcnodes with multiple data_name", {
    # Create a test modules with mock data
    test_module_1 <- list(
      node_list = list(
        p_a = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2), type = "0", nvariates = 2),
            max = mcdata(c(0.2, 0.3), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        p_b = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.4, 0.5), type = "0", nvariates = 2),
            max = mcdata(c(0.6, 0.7), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_x",
          keys = c("category")
        ),
        times_n = list(
          mcnode = mcdata(c(3, 4), type = "0", nvariates = 2),
          data_name = "data_x",
          keys = c("category")
        )
      ),
      data = list(
        data_x = data.frame(
          category = c("A", "B"),
          scenario_id = c("0", "0"),
          times_n = c(3, 4)
        )
      )
    )

    test_module_2 <- setup_test_mcmodule()

    # Prefix the second module's node names to avoid conflicts
    names(test_module_2$node_list) <- paste0(
      "test_module_2_",
      names(test_module_2$node_list)
    )

    test_module <- combine_modules(test_module_1, test_module_2)

    # Check that the distinct trial nodes retain their data sources
    expect_identical(anyDuplicated(names(test_module$node_list)), 0L)
    expect_identical(test_module$node_list$times_n$data_name, "data_x")
    expect_identical(
      test_module$node_list$test_module_2_times_n$data_name,
      "test_data"
    )

    # At least one with agg mcmodules
    test_module <- at_least_one(
      test_module,
      c("p_a", "test_module_2_p_2"),
      name = "p_combined_1"
    )

    # Check both data_names are stored
    expect_equal(
      test_module$node_list$p_combined_1$data_name,
      c("data_x", "test_data")
    )
    expect_equal(
      test_module$node_list$p_combined_1$summary$category,
      c("A", "B", "A", "B")
    )

    # Combine in at_least_one
    test_module <- at_least_one(
      mcmodule = test_module,
      mc_names = c("p_combined_1", "p_b"),
      name = "p_combined_2"
    )

    # Check both data_names are stored and dimensions
    expect_equal(
      test_module$node_list$p_combined_2$data_name,
      c("data_x", "test_data")
    )
    expect_equal(
      test_module$node_list$p_combined_2$summary$category,
      c("A", "B", "A", "B")
    )

    # Combine in trial_totals
    test_module <- trial_totals(
      mcmodule = test_module,
      mc_names = c("p_combined_1", "p_b"),
      trials_n = "times_n",
      name = "p_combined_3"
    )

    # Check data_names and dimensions
    expect_equal(
      test_module$node_list$p_combined_3_set$data_name,
      c("data_x", "test_data")
    )
    expect_equal(
      test_module$node_list$p_combined_3_set$summary$category,
      c("A", "B", "A", "B")
    )
    expect_equal(dim(test_module$node_list$p_b$mcnode)[3], 2)
    expect_equal(dim(test_module$node_list$p_b_set$mcnode)[3], 4)
  })

  test_that("at_least_one combines compatible sample-design dimensions", {
    # We use a new env because nodes are created in the environment when using matrix_to_mcnodes
    node_environment <- new.env()

    matrix_to_mcnodes(
      X = data.frame(
        p_a = c(0.10, 0.20, 0.30)
      ),
      envir = node_environment
    )

    # One deterministic value, compatible with all simulations of p_a
    p_b <- mc2d::mcdata(
      0.40,
      type = "0",
      nvariates = 1
    )

    module <- structure(
      list(
        data = list(),
        node_list = list(
          p_a = list(
            mcnode = node_environment$p_a,
            from_sample_design = TRUE
          ),
          p_b = list(
            mcnode = p_b,
            from_sample_design = TRUE
          )
        )
      ),
      class = "mcmodule"
    )

    expect_no_error(
      result <- at_least_one(
        mcmodule = module,
        mc_names = c("p_a", "p_b"),
        name = "p_any",
        summary = FALSE
      )
    )

    expected <- 1 - (
      (1 - node_environment$p_a) *
        (1 - p_b)
    )

    expect_equal(
      result$node_list$p_any$mcnode,
      expected
    )

    expect_true(
      result$node_list$p_any$from_sample_design
    )
  })

  test_that("trial_totals works with explicit data_name argument", {
    # Reuse module from previous test
    test_module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2), type = "0", nvariates = 2),
            max = mcdata(c(0.2, 0.3), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_a",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.4, 0.5), type = "0", nvariates = 2),
            max = mcdata(c(0.6, 0.7), type = "0", nvariates = 2),
            nvariates = 2
          ),
          data_name = "data_b",
          keys = c("category")
        ),
        times_n = list(
          mcnode = mcdata(c(3, 4), type = "0", nvariates = 2),
          data_name = "data_a",
          keys = c("category")
        )
      ),
      data = list(
        data_a = data.frame(
          category = c("A", "B"),
          scenario_id = c("0", "0"),
          times_n = c(3, 4)
        ),
        data_b = data.frame(category = c("B", "A"), scenario_id = c("0", "0"))
      )
    )

    expect_message(
      result <- trial_totals(
        mcmodule = test_module,
        mc_names = c("p_1", "p_2"),
        trials_n = "times_n",
        data_name = "data_a"
      ),
      "Using data_name 'data_a' for node creation"
    )

    expect_equal(result$node_list$p_all_set$data_name, c("data_a", "data_b"))
  })

  test_that(
    "trial_totals retrieves non-sampled counts from module data if sample design is provided",
    {
      data <- data.frame(
        scenario_id = "0",
        trials_n = 10
      )

      sample_design <- data.frame(
        p_event = c(0.01, 0.02, 0.03)
      )

      module <- eval_module(
        exp = list(
          example = quote({
            result <- p_event
          })
        ),
        data = data,
        sample_design = sample_design
      )

      expect_warning(
        result <- trial_totals(
          mcmodule = module,
          mc_names = "result",
          trials_n = "trials_n",
          sample_design = sample_design
        ),
        "creating a deterministic node"
      )

      expect_true("trials_n" %in% names(result$node_list))
      expect_identical(
        result$node_list$trials_n$type,
        "in_node"
      )
      expect_equal(
        as.numeric(result$node_list$trials_n$mcnode),
        10
      )
    }
  )

  test_that("agg_variates works with filtered mcnodes (mc_filter integration)", {
    # Create test module with grouped data
    test_module <- list(
      node_list = list(
        contact = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(
              c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6),
              type = "0",
              nvariates = 6
            ),
            max = mcdata(
              c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7),
              type = "0",
              nvariates = 6
            ),
            nvariates = 6
          ),
          data_name = "contact_data",
          keys = c("visit_type", "scenario_id")
        )
      ),
      data = list(
        contact_data = data.frame(
          visit_type = c(
            "vehicle",
            "vehicle",
            "vehicle",
            "person",
            "person",
            "person"
          ),
          scenario_id = c("0", "0", "0", "0", "0", "0"),
          fomite_id = c(
            "wheels_1",
            "wheels_2",
            "boots",
            "boots",
            "equipment",
            "gloves"
          )
        )
      )
    )

    # Filter to vehicle visits only
    filtered_module <- mc_filter(
      test_module,
      "contact",
      visit_type == "vehicle",
      suffix = "veh"
    )

    # Verify filtered node has correct dimensions
    expect_equal(dim(filtered_module$node_list$contact_veh$mcnode)[3], 3)

    # Now aggregate the filtered node
    agg_module <- agg_variates(
      filtered_module,
      "contact_veh",
      agg_keys = "scenario_id"
    )

    # Check that aggregated node was created successfully
    expect_true("contact_veh_agg" %in% names(agg_module$node_list))
    expect_true(is.mcnode(agg_module$node_list$contact_veh_agg$mcnode))

    # Check metadata
    expect_equal(agg_module$node_list$contact_veh_agg$type, "agg_total")
  })

  test_that("agg_variates handles single-variate groups correctly (edge case)", {
    # Create test module where some groups will have only 1 variate
    test_module <- list(
      node_list = list(
        risk = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3, 0.4, 0.5), type = "0", nvariates = 5),
            max = mcdata(c(0.2, 0.3, 0.4, 0.5, 0.6), type = "0", nvariates = 5),
            nvariates = 5
          ),
          data_name = "test_data",
          keys = c("category", "scenario_id")
        )
      ),
      data = list(
        test_data = data.frame(
          category = c("A", "B", "C", "D", "E"),
          scenario_id = c("0", "0", "0", "1", "1"),
          stringsAsFactors = FALSE
        )
      )
    )

    # Aggregate by scenario_id
    # Group 1 (scenario "0"): 3 variates (A, B, C)
    # Group 2 (scenario "1"): 2 variates (D, E) - different from first group size
    result <- agg_variates(
      test_module,
      "risk",
      agg_keys = "scenario_id"
    )

    # Check that aggregation succeeded
    expect_true("risk_agg" %in% names(result$node_list))
    expect_true(is.mcnode(result$node_list$risk_agg$mcnode))

    # Check that result has correct dimensions (2 groups)
    expect_equal(dim(result$node_list$risk_agg$mcnode)[3], 2)

    # Check summary
    expect_equal(nrow(result$node_list$risk_agg$summary), 2)
  })
  test_that("agg_variates handles from_sample_design nodes correctly", {
    # Create test module with a node from sample design
    sample_design <- data.frame(
      input_a = c(0.1, 0.2, 0.3),
      input_b = c(0.4, 0.5, 0.6)
    )
    sample_module <- eval_module(
      exp = list(
        sample_exp = quote({
          result_a <- input_a * 2
          result_b <- input_b * result_a
        })
      ),
      data = NULL,
      sample_design = sample_design
    )

    # Aggregate the results
    result <- agg_variates(
      sample_module,
      mc_name = c("result_b")
    )

    # Check that the aggregated node is created and has correct metadata
    expect_true("result_b_agg" %in% names(result$node_list))
    expect_true(is.mcnode(result$node_list$result_b_agg$mcnode))
    expect_equal(result$node_list$result_b_agg$from_sample_design, TRUE)
  })

  test_that("agg_variates handles from_sample_design nodes with data and keys correctly", {
    # Create test module with a node from sample design
    sample_design <- data.frame(
      input_a = c(0.1, 0.2, 0.3),
      input_b = c(0.4, 0.5, 0.6)
    )

    sample_data <- data.frame(
      input_a = c(0.1, 0.2, 0.3, 0.1, 0.2, 0.3),
      input_b = c(0.4, 0.5, 0.6, 0.4, 0.5, 0.6),
      category = c("A", "B", "C", "A", "B", "C"),
      group = c("G1", "G1", "G1", "G2", "G2", "G2")
    )

    sample_module <- eval_module(
      exp = list(
        sample_exp = quote({
          result_a <- input_a * 2
          result_b <- input_b * result_a
        })
      ),
      data = sample_data,
      sample_design = sample_design
    )

    # Aggregate the results
    result <- agg_variates(
      sample_module,
      mc_name = c("result_b"),
      agg_keys = c("category")
    )
    # Check that the aggregated node is created and has correct metadata
    expect_true("result_b_agg" %in% names(result$node_list))
    expect_true(is.mcnode(result$node_list$result_b_agg$mcnode))
    expect_equal(result$node_list$result_b_agg$from_sample_design, TRUE)
  })

  test_that("agg_variates works correctly with custom agg_func", {
    # Create test data
    test_module <- list(
      node_list = list(
        p_1 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.1, 0.2, 0.3), type = "0", nvariates = 3),
            max = mcdata(c(0.2, 0.3, 0.4), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        ),
        p_2 = list(
          mcnode = mcstoc(
            runif,
            min = mcdata(c(0.5, 0.6, 0.7), type = "0", nvariates = 3),
            max = mcdata(c(0.6, 0.7, 0.8), type = "0", nvariates = 3),
            nvariates = 3
          ),
          data_name = "test_data",
          keys = c("category")
        )
      ),
      data = list(
        test_data = data.frame(
          category = c("A", "B", "C"),
          scenario_id = c("0", "0", "0")
        )
      )
    )

    # NULL defaults to probability aggregation
    result_default <- agg_variates(
      test_module,
      "p_1",
      summary = FALSE
    )

    result_prob <- agg_variates(
      test_module,
      "p_1",
      agg_func = "prob",
      summary = FALSE
    )

    expect_equal(
      result_default$node_list[["p_1_agg"]]$mcnode,
      result_prob$node_list[["p_1_agg"]]$mcnode
    )
    expect_equal(
      result_default$node_list[["p_1_agg"]]$description,
      "Combined probability assuming independence by: scenario_id"
    )

    # Sum aggregation
    result_sum <- agg_variates(
      test_module,
      "p_1",
      agg_func = "sum",
      summary = FALSE
    )

    expect_equal(
      result_sum$node_list[["p_1_agg"]]$description,
      "Sum by: scenario_id"
    )

    # Average aggregation
    result_avg <- agg_variates(
      test_module,
      "p_1",
      agg_func = "avg",
      summary = FALSE
    )

    expect_equal(
      result_avg$node_list[["p_1_agg"]]$description,
      "Average value by: scenario_id"
    )

    # Custom aggregation function
    custom_product <- function(x) {
      Reduce("*", x)
    }

    result_custom <- agg_variates(
      test_module,
      "p_1",
      agg_func = custom_product,
      summary = FALSE
    )

    variates <- lapply(
      seq_len(dim(test_module$node_list$p_1$mcnode)[3]),
      function(i) {
        mc2d::extractvar(test_module$node_list$p_1$mcnode, i)
      }
    )
    expected_custom <- Reduce("*", variates)

    expect_equal(
      result_custom$node_list[["p_1_agg"]]$mcnode,
      expected_custom
    )
    expect_equal(
      result_custom$node_list[["p_1_agg"]]$description,
      "Custom aggregation by: scenario_id"
    )
    expect_equal(
      result_custom$node_list[["p_1_agg"]]$node_expression,
      "Custom aggregation of p_1 by: scenario_id"
    )

    expect_error(
      agg_variates(
        test_module,
        "p_1",
        agg_func = function(x) 1,
        summary = FALSE
      ),
      "Custom aggregation function must return one mcnode"
    )
    expect_error(
      agg_variates(
        test_module,
        "p_1",
        agg_func = function(x) mc2d::addvar(x[[1]], x[[1]]),
        summary = FALSE
      ),
      "Custom aggregation function must return one mcnode"
    )

    # Error handling
    expect_error(
      agg_variates(test_module, "p_1", agg_func = "invalid"),
      "`agg_func` must be NULL, a function"
    )
    expect_error(
      agg_variates(test_module, "p_1", agg_func = 1),
      "`agg_func` must be NULL, a function"
    )
    expect_error(
      agg_variates(test_module, "nonexistent_node"),
      "not found"
    )

    # Warn when default probability aggregation is used with values greater than 1
    suspicious_module <- test_module
    suspicious_module$node_list$p_1$mcnode <-
      suspicious_module$node_list$p_1$mcnode + 1

    expect_warning(
      agg_variates(
        suspicious_module,
        "p_1",
        summary = FALSE
      ),
      "`p_1` contains values greater than 1"
    )

    # Explicit methods do not trigger the default-aggregation warning
    expect_no_warning(
      agg_variates(
        suspicious_module,
        "p_1",
        agg_func = "prob",
        summary = FALSE
      )
    )

    expect_no_warning(
      agg_variates(
        suspicious_module,
        "p_1",
        agg_func = "sum",
        summary = FALSE
      )
    )

    expect_no_warning(
      agg_variates(
        suspicious_module,
        "p_1",
        agg_func = function(x) Reduce("+", x),
        summary = FALSE
      )
    )
  })


  test_that("trial_totals if_not_sampled controls fixed fallback values", {
    sample_design <- data.frame(p_input = c(0.1, 0.2, 0.3))
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 10, max = 20"),
      stringsAsFactors = FALSE
    )

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    expect_message(
      totals <- trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE,
        if_not_sampled = "max"
      ),
      "using fixed value 20 \\(max of sample_space\\)"
    )

    expect_equal(as.numeric(totals$node_list$n_trials$mcnode), rep(20, 3))

    expect_error(
      trial_totals(
        mcmodule = module,
        mc_names = "p_event",
        trials_n = "n_trials",
        mctable = mctable,
        sample_design = sample_design,
        summary = FALSE,
        if_not_sampled = "exclude"
      ),
      "should be one of"
    )
  })

  test_that("trial_totals sets from_sample_design_fixed = FALSE for sampled inputs", {
    sample_design <- data.frame(
      p_input = c(0.1, 0.2, 0.3),
      n_trials = c(10, 20, 30)
    )
    mctable <- data.frame(
      mcnode = c("p_input", "n_trials"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 10, max = 30"),
      stringsAsFactors = FALSE
    )

    module <- eval_module(
      exp = list(example = quote({
        p_event <- p_input
      })),
      data = NULL,
      mctable = mctable,
      sample_design = sample_design
    )

    totals <- trial_totals(
      mcmodule = module,
      mc_names = "p_event",
      trials_n = "n_trials",
      mctable = mctable,
      sample_design = sample_design,
      summary = FALSE
    )

    n_node <- totals$node_list$n_trials
    expect_true(isTRUE(n_node$from_sample_design))
    expect_identical(n_node$from_sample_design_fixed, FALSE)
    expect_equal(as.numeric(n_node$mcnode), c(10, 20, 30))
  })

  test_that("agg_variates keeps from_sample_design_fixed for sample-design nodes", {
    sample_design <- data.frame(input_a = c(0.1, 0.2, 0.3))
    sample_data <- data.frame(
      category = c("A", "B"),
      input_a = c(0.1, 0.2)
    )
    mctable <- data.frame(
      mcnode = c("input_a", "input_b"),
      mc_func = NA,
      sample_space = c("min = 0, max = 1", "min = 0.4, max = 0.6"),
      stringsAsFactors = FALSE
    )

    sample_module <- eval_module(
      exp = list(
        sample_exp = quote({
          result_a <- input_a * input_b
        })
      ),
      data = sample_data,
      mctable = mctable,
      sample_design = sample_design
    )

    expect_true(isTRUE(sample_module$node_list$input_b$from_sample_design_fixed))

    result <- agg_variates(
      sample_module,
      mc_name = "input_b",
      agg_keys = "category"
    )
    expect_true(isTRUE(result$node_list$input_b_agg$from_sample_design))
    expect_true(isTRUE(result$node_list$input_b_agg$from_sample_design_fixed))

    result_a <- agg_variates(
      sample_module,
      mc_name = "input_a",
      agg_keys = "category"
    )
    expect_identical(result_a$node_list$input_a_agg$from_sample_design_fixed, FALSE)
  })
})
