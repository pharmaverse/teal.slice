# initialize ----
testthat::test_that("constructor accepts data.frame object with a dataname", {
  testthat::expect_no_error(DataframeFilteredDataset$new(dataset = head(iris), dataname = "iris"))
  testthat::expect_error(DataframeFilteredDataset$new(dataset = head(iris)), "argument .+ missing, with no default")
  testthat::expect_error(DataframeFilteredDataset$new(dataname = "iris"), "argument .+ missing, with no default")
  testthat::expect_error(DataframeFilteredDataset$new(dataset = as.list(iris)), "Assertion on 'dataset' failed")
  testthat::expect_error(
    DataframeFilteredDataset$new(dataset = iris, dataname = iris), "Assertion on 'dataname' failed"
  )
})

testthat::test_that("filter_states list is initialized with single `FilterStates` element named filter", {
  testfd <- R6::R6Class(
    "testfd",
    inherit = DataframeFilteredDataset,
    public = list(
      get_filter_states = function() private$filter_states
    )
  )
  filtered_dataset <- testfd$new(dataset = iris, dataname = "iris")
  testthat::expect_identical(names(filtered_dataset$get_filter_states()), "filter")
})


# set_filter_state ----
testthat::test_that("set_filter_state accepts `teal_slices`", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")

  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE)
  )
  testthat::expect_no_error(dataset$set_filter_state(state = fs))
  testthat::expect_error(dataset$set_filter_state(state = list(fs[[1]], fs[[2]])), "Assertion on 'state' failed")
})


# get_filter_state ----
testthat::test_that("set_filter_state sets `teal_slice`", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length", choices = c(4.3, 7.9), selected = c(5.1, 6.4),
      keep_na = FALSE, keep_inf = FALSE, fixed = FALSE, anchored = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), multiple = TRUE, selected = c("setosa", "versicolor"),
      keep_na = FALSE, keep_inf = FALSE, fixed = FALSE, anchored = FALSE
    ),
    count_type = "all",
    include_varnames = list(iris = colnames(iris))
  )
  dataset$set_filter_state(fs)
  expect_identical_slices(dataset$get_filter_state(), fs)
})


# format ---
testthat::test_that("format returns a properly formatted string representation", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length", choices = c(4.3, 7.9), selected = c(5.1, 6.4),
      keep_inf = FALSE, fixed = FALSE, anchored = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), selected = c("setosa", "versicolor"),
      keep_na = FALSE, fixed = FALSE, anchored = FALSE
    ),
    count_type = "all",
    include_varnames = list(iris = colnames(iris))
  )
  dataset$set_filter_state(fs)
  testthat::expect_equal(
    shiny::isolate(dataset$format()),
    paste0(
      "DataframeFilteredDataset:\n",
      format(shiny::isolate(dataset$get_filter_state()))
    )
  )
  testthat::expect_equal(
    shiny::isolate(dataset$format(show_all = TRUE)),
    paste0(
      "DataframeFilteredDataset:\n",
      format(shiny::isolate(dataset$get_filter_state()), show_all = TRUE)
    )
  )
})

# print ---
testthat::test_that("print returns a properly formatted string representation", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length", choices = c(4.3, 7.9), selected = c(5.1, 6.4),
      keep_inf = FALSE, fixed = FALSE, anchored = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), selected = c("setosa", "versicolor"),
      keep_na = FALSE, fixed = FALSE, anchored = FALSE
    ),
    count_type = "all",
    include_varnames = list(iris = colnames(iris))
  )
  dataset$set_filter_state(fs)

  testthat::expect_equal(
    utils::capture.output(cat(dataset$print())),
    c("DataframeFilteredDataset:", utils::capture.output(print(shiny::isolate(dataset$get_filter_state()))))
  )
  testthat::expect_equal(
    utils::capture.output(cat(dataset$print(show_all = TRUE))),
    c(
      "DataframeFilteredDataset:",
      utils::capture.output(print(shiny::isolate(dataset$get_filter_state()), show_all = TRUE))
    )
  )
})

# remove_filter_state ----
testthat::test_that("remove_filter_state removes desired filter", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE)
  )
  dataset$set_filter_state(state = fs)
  dataset$remove_filter_state(teal_slices(teal_slice(dataname = "iris", varname = "Species")))
  testthat::expect_length(shiny::isolate(dataset$get_filter_state()), 1)
})

testthat::test_that("remove_filter_state can remove multiple filters", {
  dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE)
  )
  dataset$set_filter_state(state = fs)
  dataset$remove_filter_state(
    teal_slices(
      teal_slice(dataname = "iris", varname = "Sepal.Length"),
      teal_slice(dataname = "iris", varname = "Species")
    )
  )

  testthat::expect_length(shiny::isolate(dataset$get_filter_state()), 0)
})


# get_filter_overview ----
testthat::test_that("get_filter_overview returns overview data.frame with obs filter counts", {
  dataset_iris <- DataframeFilteredDataset$new(dataset = head(iris), dataname = "iris")
  testthat::expect_equal(
    shiny::isolate(dataset_iris$get_filter_overview()),
    data.frame(dataname = "iris", obs = 6, obs_filtered = 6)
  )
})

testthat::test_that("get_filter_overview returns overview data.frame with obs filter counts", {
  dataset_iris <- DataframeFilteredDataset$new(dataset = head(iris), dataname = "iris")
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 5.1), keep_na = FALSE, keep_inf = FALSE)
  )
  dataset_iris$set_filter_state(fs)
  testthat::expect_equal(
    shiny::isolate(dataset_iris$get_filter_overview()),
    data.frame(dataname = "iris", obs = 6, obs_filtered = 1)
  )
})

testthat::test_that("get_filter_overview returns overview data.frame with obs and subject filter counts  ", {
  dataset_iris <- DataframeFilteredDataset$new(dataset = head(iris), dataname = "iris", keys = "Species")
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 5.1), keep_na = FALSE, keep_inf = FALSE)
  )
  dataset_iris$set_filter_state(fs)
  testthat::expect_equal(
    shiny::isolate(dataset_iris$get_filter_overview()),
    data.frame(dataname = "iris", obs = 6, obs_filtered = 1, subjects = 1, subjects_filtered = 1)
  )
})

testthat::test_that("get_filter_overview counts subjects of the unfiltered data only once", {
  dataset_iris <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris", keys = "Species")
  count_subjects_original <- .count_subjects
  n_calls <- 0L
  testthat::with_mocked_bindings(
    .count_subjects = function(data, keys) {
      n_calls <<- n_calls + 1L
      count_subjects_original(data, keys)
    },
    {
      shiny::isolate(dataset_iris$get_filter_overview())
      # On initialiation: unfiltered and filtered data;
      testthat::expect_equal(n_calls, 2L)
      dataset_iris$set_filter_state(
        teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa"))
      )
      shiny::isolate(dataset_iris$get_filter_overview())
    }
  )
  # after setting filter: only filtered data
  testthat::expect_equal(n_calls, 3L)
})

testthat::test_that("get_filter_overview keeps unfiltered counts and updates filtered counts after filter change", {
  dataset_iris <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris", keys = "Species")
  testthat::expect_equal(
    shiny::isolate(dataset_iris$get_filter_overview()),
    data.frame(dataname = "iris", obs = 150, obs_filtered = 150, subjects = 3, subjects_filtered = 3)
  )
  dataset_iris$set_filter_state(
    teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa"))
  )
  testthat::expect_equal(
    shiny::isolate(dataset_iris$get_filter_overview()),
    data.frame(dataname = "iris", obs = 150, obs_filtered = 50, subjects = 3, subjects_filtered = 1)
  )
})


# get_call ----
testthat::test_that("get_call returns a list of `<-` calls or NULL", {
  filtered_dataset <- DataframeFilteredDataset$new(
    dataset = iris, dataname = "iris"
  )
  testthat::expect_null(shiny::isolate(filtered_dataset$get_call()))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE)
  )
  filtered_dataset$set_filter_state(state = fs)

  checkmate::expect_list(shiny::isolate(filtered_dataset$get_call()), types = "<-")
})


# filtering cache ----
testthat::describe("data filtered for the counts of a filter card", {
  # counts the evaluated filter calls
  local_count_evals <- function(envir = parent.frame()) {
    n <- new.env()
    n$evals <- 0L
    orig <- eval_expr_with_msg
    testthat::local_mocked_bindings(
      eval_expr_with_msg = function(expr, env) {
        n$evals <- n$evals + 1L
        orig(expr, env)
      },
      .env = envir
    )
    n
  }
  slices <- function(species = NULL) {
    teal_slices(
      teal_slice(dataname = "iris", varname = "Species", selected = species),
      teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5, 7))
    )
  }
  filtered_for <- function(dataset, sid) {
    shiny::isolate(dataset$.__enclos_env__$private$data_filtered_fun(sid))
  }

  it("reuses the filtered data when the card's own filter is inactive", {
    n <- local_count_evals()
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    dataset$set_filter_state(slices())
    full <- filtered_for(dataset, "")
    testthat::expect_identical(n$evals, 1L)
    card <- filtered_for(dataset, "iris Species")
    testthat::expect_identical(n$evals, 1L)
    testthat::expect_identical(card$Species, full$Species)
  })

  it("reuses the previous filtered data when the card starts filtering", {
    n <- local_count_evals()
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    dataset$set_filter_state(slices())
    before <- filtered_for(dataset, "")
    dataset$set_filter_state(slices(species = "setosa"))
    after <- filtered_for(dataset, "")
    testthat::expect_identical(n$evals, 2L)
    testthat::expect_true(all(after$Species == "setosa"))
    card <- filtered_for(dataset, "iris Species")
    testthat::expect_identical(n$evals, 2L)
    testthat::expect_identical(card$Species, before$Species)
  })

  it("evaluates a call that was not evaluated before", {
    n <- local_count_evals()
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    dataset$set_filter_state(slices(species = "setosa"))
    filtered_for(dataset, "")
    card <- filtered_for(dataset, "iris Species")
    testthat::expect_identical(n$evals, 2L)
    testthat::expect_identical(
      nrow(card),
      sum(iris$Sepal.Length >= 5 & iris$Sepal.Length <= 7)
    )
  })

  it("keeps only the columns of the filter variables", {
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    dataset$set_filter_state(slices())
    full <- filtered_for(dataset, "")
    testthat::expect_identical(names(full), names(iris))
    cache <- dataset$.__enclos_env__$private$filtering_cache
    testthat::expect_length(cache, 1L)
    testthat::expect_setequal(names(cache[[1]]$data), c("Species", "Sepal.Length"))
    testthat::expect_identical(filtered_for(dataset, "iris Species"), cache[[1]]$data)
  })

  it("reads the column of a filter added after the result was kept", {
    n <- local_count_evals()
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    dataset$set_filter_state(slices())
    filtered_for(dataset, "")
    # an inactive filter does not change the call, but its column was not kept
    dataset$set_filter_state(teal_slices(teal_slice(dataname = "iris", varname = "Petal.Width")))
    card <- filtered_for(dataset, "iris Petal.Width")
    testthat::expect_identical(n$evals, 2L)
    testthat::expect_true("Petal.Width" %in% names(card))
    cache <- dataset$.__enclos_env__$private$filtering_cache
    testthat::expect_setequal(names(cache[[1]]$data), c("Species", "Sepal.Length", "Petal.Width"))
  })

  it("keeps at most two results", {
    dataset <- DataframeFilteredDataset$new(dataset = iris, dataname = "iris")
    for (sp in c("setosa", "versicolor", "virginica")) {
      dataset$set_filter_state(slices(species = sp))
      filtered_for(dataset, "")
    }
    testthat::expect_length(dataset$.__enclos_env__$private$filtering_cache, 2L)
  })

  it("evaluates the call again when the join keys of the parent data change", {
    n <- local_count_evals()
    adsl <- data.frame(USUBJID = sprintf("S%02d", 1:10), SEX = rep(c("F", "M"), 5))
    adae <- data.frame(USUBJID = rep(adsl$USUBJID, each = 2), AESEV = rep(c("MILD", "SEVERE"), 10))
    parent <- shiny::reactiveVal(adsl)
    dataset <- DataframeFilteredDataset$new(
      dataset = adae, dataname = "ADAE", parent_name = "ADSL", parent = parent,
      join_keys = c(USUBJID = "USUBJID")
    )
    dataset$set_filter_state(teal_slices(teal_slice(dataname = "ADAE", varname = "AESEV")))
    filtered_for(dataset, "")
    filtered_for(dataset, "ADAE AESEV")
    testthat::expect_identical(n$evals, 1L)
    parent(adsl[adsl$SEX == "F", ])
    card <- filtered_for(dataset, "ADAE AESEV")
    testthat::expect_identical(n$evals, 2L)
    testthat::expect_identical(nrow(card), 10L)
  })
})
