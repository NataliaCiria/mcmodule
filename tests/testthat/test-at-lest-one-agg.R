suppressMessages({
  agg_keys_113 <- c("scenario_id", "mov_id", "health_id")

  make_agg_module_113 <- function(order = seq_len(5L), keep_variates = FALSE) {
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
        mcnode = mc2d::mcdata(data[[input]], type = "0", nvariates = nrow(data)),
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
        agg_keys = agg_keys_113,
        agg_suffix = "hag",
        keep_variates = keep_variates
      )
    }

    module
  }

  # Independent numeric reference (base R, not agg_variates()).
  # One aggregated probability per group, in first-appearance order.
  group_reference_113 <- function(module, node_name) {
    data <- module$data$animals
    key_tab <- unique(data[agg_keys_113])
    vapply(seq_len(nrow(key_tab)), function(i) {
      rows <- data$scenario_id == key_tab$scenario_id[i] &
        data$mov_id == key_tab$mov_id[i] &
        data$health_id == key_tab$health_id[i]
      1 - prod(1 - data[[node_name]][rows])
    }, numeric(1))
  }

  test_that("at_least_one combines three aligned aggregated nodes (#113)", {
    module <- make_agg_module_113()

    expect_no_error(result <- at_least_one(
      module,
      c("p_a_hag", "p_b_hag", "p_c_hag"),
      name = "p_any"
    ))

    node <- result$node_list$p_any
    expect_s3_class(node$mcnode, "mcnode")
    expect_equal(node$type, "total")
    expect_identical(sort(node$param), sort(c("p_a_hag", "p_b_hag", "p_c_hag")))
    expect_identical(node$agg_keys, agg_keys_113)

    # One row/variates per aggregated group, not per original data row
    expected_keys <- unique(module$data$animals[agg_keys_113])
    expect_equal(dim(node$mcnode)[3], nrow(expected_keys))
    expect_equal(nrow(node$summary), nrow(expected_keys))

    # Values against an independent reference
    expected <- 1 - (1 - group_reference_113(module, "p_a")) *
      (1 - group_reference_113(module, "p_b")) *
      (1 - group_reference_113(module, "p_c"))
    expect_equal(as.numeric(node$mcnode), expected)
  })

  test_that("at_least_one combines two aligned aggregated nodes (#113)", {
    module <- make_agg_module_113()

    expect_no_error(result <- at_least_one(
      module,
      c("p_a_hag", "p_b_hag"),
      name = "p_two"
    ))

    node <- result$node_list$p_two
    expect_s3_class(node$mcnode, "mcnode")

    # Regression guard: the summary must have one row per aggregated group,
    # not a matched keys_xy table with extra rows (the "key data have N rows
    # but mcnode has M variates" failure seen in farmrisk_dev).
    expected_keys <- unique(module$data$animals[agg_keys_113])
    expect_equal(dim(node$mcnode)[3], nrow(expected_keys))
    expect_equal(nrow(node$summary), nrow(expected_keys))
    expect_equal(nrow(mc_keys(result, "p_two")), nrow(expected_keys))

    expected <- 1 - (1 - group_reference_113(module, "p_a")) *
      (1 - group_reference_113(module, "p_b"))
    expect_equal(as.numeric(node$mcnode), expected)
  })

  test_that("at_least_one combines aligned keep_variates aggregated nodes (#113)", {
    module <- make_agg_module_113(keep_variates = TRUE)
    data <- module$data$animals
    n_original <- nrow(data)

    expect_no_error(result <- at_least_one(
      module,
      c("p_a_hag", "p_b_hag", "p_c_hag"),
      name = "p_any"
    ))

    node <- result$node_list$p_any
    expect_equal(dim(node$mcnode)[3], n_original)
    expect_equal(nrow(node$summary), n_original)
    expect_true(isTRUE(node$keep_variates))

    # Values: each original variate carries its group's combined probability
    group_p <- 1 - (1 - group_reference_113(module, "p_a")) *
      (1 - group_reference_113(module, "p_b")) *
      (1 - group_reference_113(module, "p_c"))
    key_tab <- unique(data[agg_keys_113])
    grp_index <- vapply(seq_len(n_original), function(i) {
      which(key_tab$scenario_id == data$scenario_id[i] &
        key_tab$mov_id == data$mov_id[i] &
        key_tab$health_id == data$health_id[i])[1]
    }, integer(1))
    expect_equal(as.numeric(node$mcnode), group_p[grp_index])
  })

  test_that("at_least_one alignment is robust to input row order (#113)", {
    # First-appearance group order differs from sorted order
    module <- make_agg_module_113(c(4L, 1L, 3L, 5L, 2L))

    expect_no_error(result <- at_least_one(
      module,
      c("p_a_hag", "p_b_hag", "p_c_hag"),
      name = "p_any"
    ))

    expected <- 1 - (1 - group_reference_113(module, "p_a")) *
      (1 - group_reference_113(module, "p_b")) *
      (1 - group_reference_113(module, "p_c"))
    expect_equal(as.numeric(result$node_list$p_any$mcnode), expected)
  })

  test_that("unaligned aggregated nodes still fall back to two-node matching (#113)", {
    module <- make_agg_module_113()
    # Aggregate p_a by a different key set -> different complete key table
    module <- agg_variates(
      mcmodule = module,
      mc_name = "p_a",
      agg_keys = c("scenario_id", "mov_id")
    )

    # More than two unaligned nodes must still error (unchanged behaviour)
    expect_error(
      at_least_one(module, c("p_a_hag", "p_b_hag", "p_a_agg")),
      "exactly two mc_nodes"
    )
  })

  test_that("a single aggregated node passes through unchanged (#113)", {
    module <- make_agg_module_113()

    expect_no_error(result <- at_least_one(module, "p_a_hag", name = "p_only"))

    node <- result$node_list$p_only
    expect_equal(
      as.numeric(node$mcnode),
      as.numeric(module$node_list$p_a_hag$mcnode)
    )
  })

})