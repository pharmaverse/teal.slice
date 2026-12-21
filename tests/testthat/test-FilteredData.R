# initialize ----
testthat::test_that("constructor accepts all types of datasets", {
  testthat::skip_if_not_installed("MultiAssayExperiment")
  utils::data(miniACC, package = "MultiAssayExperiment")

  testthat::expect_no_error(FilteredData$new(list("logical" = c(TRUE, FALSE))))
  testthat::expect_no_error(FilteredData$new(list("integer" = 1:10)))
  testthat::expect_no_error(FilteredData$new(list("numeric" = 1:10 * 1)))
  testthat::expect_no_error(FilteredData$new(list("character" = letters)))
  testthat::expect_no_error(FilteredData$new(list("factor" = as.factor(letters))))
  testthat::expect_no_error(FilteredData$new(list("list" = as.list(letters))))
  testthat::expect_no_error(FilteredData$new(list("function" = function() letters)))

  testthat::expect_no_error(FilteredData$new(list("array" = array(1:27, dim = c(3, 3, 3)))))
  testthat::expect_no_error(FilteredData$new(list("dataframe" = iris)))
  testthat::expect_no_error(FilteredData$new(list("mae" = miniACC)))
})

testthat::test_that("constructor accepts join_keys to be join_keys or NULL", {
  testthat::expect_no_error(FilteredData$new(list(iris = iris), join_keys = teal.data::join_keys()))
  testthat::expect_no_error(FilteredData$new(list(iris = iris)))
  testthat::expect_error(
    FilteredData$new(list(iris = iris), join_keys = list()),
    "Assertion on 'join_keys' failed"
  )
})

# datanames ----
testthat::test_that("filtered_data$datanames returns character vector of datasets names", {
  filtered_data <- FilteredData$new(list(df1 = iris, df2 = iris))
  testthat::expect_identical(filtered_data$datanames(), c("df1", "df2"))
})

testthat::test_that("datanames are ordered topologically from parent to child", {
  join_keys <- teal.data::join_keys(teal.data::join_key("parent", "child", c("id" = "id")))
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  filtered_data <- FilteredData$new(list(child = head(iris2), parent = head(iris2)), join_keys = join_keys)
  testthat::expect_identical(filtered_data$datanames(), c("parent", "child"))
  filtered_data <- FilteredData$new(list(parent = head(iris2), child = head(iris2)), join_keys = join_keys)
  testthat::expect_identical(filtered_data$datanames(), c("parent", "child"))
})

# set_dataset ----
testthat::test_that("set_dataset accepts data being `data.frame`", {
  filtered_data <- FilteredData$new(data_objects = list())
  testthat::expect_no_error(filtered_data$set_dataset(data = iris, dataname = "iris"))
})

testthat::test_that("set_dataset returns self", {
  filtered_data <- FilteredData$new(data_objects = list())
  testthat::expect_identical(
    filtered_data$set_dataset(data = iris, dataname = "iris"),
    filtered_data
  )
})

testthat::test_that("set_dataset creates FilteredDataset object", {
  test_class <- R6::R6Class(
    classname = "test_class",
    inherit = FilteredData,
    public = list(
      get_filtered_datasets = function() private$filtered_datasets
    )
  )
  filtered_data <- test_class$new(data_objects = list())
  filtered_data$set_dataset(data = iris, dataname = "iris")
  checkmate::expect_list(
    filtered_data$get_filtered_datasets(),
    types = "FilteredDataset"
  )
})

testthat::test_that("set_datasets creates FilteredDataset object linked with parent", {
  test_class <- R6::R6Class(
    classname = "test_class",
    inherit = FilteredData,
    public = list(
      get_filtered_datasets = function() private$filtered_datasets
    )
  )
  join_keys <- teal.data::join_keys(teal.data::join_key("parent", "child", c("id" = "id")))
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  filtered_data <- test_class$new(data_objects = list(), join_keys = join_keys)
  filtered_data$set_dataset(data = head(iris), dataname = "parent")
  filtered_data$set_dataset(data = head(iris), dataname = "child")
  testthat::expect_identical(
    shiny::isolate(filtered_data$get_call("child"))[[1]],
    quote(child <- dplyr::semi_join(x = child, y = parent[, c("id"), drop = FALSE], by = "id"))
  )
})


# get_keys ----
testthat::test_that("get_join_keys returns empty join_keys object", {
  filtered_data <- FilteredData$new(list(iris = head(iris)))
  testthat::expect_s3_class(filtered_data$get_join_keys(), "join_keys")
})

testthat::test_that("get_keys returns keys of the dataset specified via join_keys", {
  join_keys <- teal.data::join_keys(teal.data::join_key("iris", "iris", "test"))
  filtered_data <- FilteredData$new(list(iris = head(iris)), join_keys = join_keys)
  testthat::expect_identical(filtered_data$get_keys("iris"), stats::setNames("test", "test"))
})

testthat::test_that("get_join_keys returns join_keys object if it exists", {
  filtered_data <- FilteredData$new(
    list(iris = head(iris), iris2 = head(iris)),
    join_keys = teal.data::join_keys(teal.data::join_key("iris", "iris2", c("Species" = "Species")))
  )
  testthat::expect_equal(
    filtered_data$get_join_keys(),
    teal.data::join_keys(
      teal.data::join_key("iris", "iris2", c("Species" = "Species"))
    )
  )
})


# get_datalabel ----
testthat::test_that("get_datalabel returns character(0) for dataset with no label", {
  this_iris <- iris
  attr(this_iris, "label") <- "Super iris"
  filtered_data <- FilteredData$new(list(iris = this_iris))
  testthat::expect_equal(filtered_data$get_datalabel("iris"), "Super iris")
})

# get_call ----
testthat::test_that("get_call returns a NULL if no filters applied", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  testthat::expect_null(shiny::isolate(datasets$get_call("iris")))
  testthat::expect_null(shiny::isolate(datasets$get_call("mtcars")))
})

testthat::test_that("get_call return a list of calls when filter applied", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE)
  )
  datasets$set_filter_state(state = fs)
  testthat::expect_identical(
    shiny::isolate(datasets$get_call("iris")),
    list(
      filter = quote(iris <- dplyr::filter(iris, Sepal.Length >= 5.1 & Sepal.Length <= 6.4))
    )
  )
  testthat::expect_identical(
    shiny::isolate(datasets$get_call("mtcars")),
    list(
      filter = quote(mtcars <- dplyr::filter(mtcars, cyl %in% c(4, 6)))
    )
  )
})

testthat::test_that("get_call raises error if dataname doesn't match available datasets", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  testthat::expect_error(shiny::isolate(datasets$get_call(dataname = "idontexist")))
})


# get_filter_expr ----
testthat::test_that("get_filter_expr returns empty string when no filters applied", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  testthat::expect_identical(shiny::isolate(get_filter_expr(datasets)), "")
})

testthat::test_that("get_filter_expr returns all filter calls as character", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE)
  )

  datasets$set_filter_state(state = fs)
  testthat::expect_identical(
    shiny::isolate(get_filter_expr(datasets)),
    paste(
      "iris <- dplyr::filter(iris, Sepal.Length >= 5.1 & Sepal.Length <= 6.4)",
      "mtcars <- dplyr::filter(mtcars, cyl %in% c(4, 6))",
      sep = "\n"
    )
  )
})


# get_data ----
testthat::test_that("get_data argument `filtered` must be a flag", {
  filtered_data <- FilteredData$new(data_objects = list("iris" = iris))
  testthat::expect_no_error(filtered_data$get_data("iris", filtered = FALSE))
  testthat::expect_error(
    filtered_data$get_data("iris", filtered = "Wrong type"), "Assertion on 'filtered' failed"
  )
})

testthat::test_that("get_data requires that dataname be subset of datanames", {
  filtered_data <- FilteredData$new(list(iris = head(iris)))
  testthat::expect_no_error(filtered_data$get_data("iris", filtered = FALSE))
  testthat::expect_error(filtered_data$get_data("mtcars", filtered = FALSE), "Assertion on 'dataname' failed")
})

testthat::test_that("get_data filtered = FALSE returns the same object as passed to the constructor", {
  filtered_data <- FilteredData$new(data_objects = list("iris" = iris))
  testthat::expect_equal(filtered_data$get_data("iris", filtered = FALSE), iris)
})

testthat::test_that("get_data returns the same object as passed to the constructor if no filter applied", {
  filtered_data <- FilteredData$new(data_objects = list("iris" = iris))
  testthat::expect_equal(shiny::isolate(filtered_data$get_data("iris")), iris)
})

testthat::test_that("get_data returns an object filtered by set filters", {
  datasets <- FilteredData$new(list(iris = iris))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE)
  )

  datasets$set_filter_state(state = fs)
  testthat::expect_identical(
    shiny::isolate(datasets$get_data("iris")),
    dplyr::filter(iris, Sepal.Length >= 5.1 & Sepal.Length <= 6.4)
  )
})

testthat::test_that("get_data of the child is dependent on the ancestor filter", {
  join_keys <- teal.data::join_keys(
    teal.data::join_key("parent", "child", c("id" = "id")),
    teal.data::join_key("child", "grandchild", c("id" = "id"))
  )
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  filtered_data <- FilteredData$new(
    list(grandchild = head(iris2), child = head(iris2), parent = head(iris2)),
    join_keys = join_keys
  )
  filtered_data$set_filter_state(teal_slices(
    teal_slice(dataname = "parent", varname = "id", selected = c(1, 1), keep_na = FALSE, keep_inf = FALSE)
  ))

  testthat::expect_identical(
    shiny::isolate(filtered_data$get_data("grandchild", filtered = TRUE)),
    dplyr::filter(iris2, id == 1)
  )
})

testthat::test_that("get_data of the child is dependent on the ancestor filter (mismatched columns)", {
  join_keys <- teal.data::join_keys(
    teal.data::join_key("parent", "child", c("pk" = "id")),
    teal.data::join_key("child", "grandchild", c("id" = "id"))
  )
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  iris_parent <- dplyr::rename(iris2, pk = "id")
  filtered_data <- FilteredData$new(
    list(grandchild = head(iris2), child = head(iris2), parent = head(iris_parent)),
    join_keys = join_keys
  )
  filtered_data$set_filter_state(teal_slices(
    teal_slice(dataname = "parent", varname = "pk", selected = c(1, 1), keep_na = FALSE, keep_inf = FALSE)
  ))

  testthat::expect_identical(
    shiny::isolate(filtered_data$get_data("grandchild", filtered = TRUE)),
    dplyr::filter(iris2, id == 1)
  )
})

testthat::describe("filtered child datasets", {
  jk <- teal.data::join_keys(
    teal.data::join_key("parent", "parent", "id"),
    teal.data::join_key("parent", "child", c(id = "pid")),
    teal.data::join_key("parent", "sibling", c(id = "pid")),
    teal.data::join_key("child", "grandchild", c(cid = "cid"))
  )
  parent <- data.frame(id = 1:5, a = letters[1:5])
  child <- data.frame(cid = 1:10, pid = rep(1:5, 2), x = c(1:9, NA))
  attr(child$x, "label") <- "x label"
  sibling <- data.frame(sid = 1:5, pid = 5:1, z = c(2, 4, 6, 8, 10))
  grandchild <- data.frame(cid = rep(1:10, 2), y = 1:20)

  # Evaluates the code shown to the user ("Show R code") on the unfiltered data.
  eval_filter_expr <- function(filtered_data) {
    env <- new.env(parent = parent.env(globalenv()))
    for (dataname in filtered_data$datanames()) {
      env[[dataname]] <- filtered_data$get_data(dataname, filtered = FALSE)
    }
    eval(parse(text = shiny::isolate(get_filter_expr(filtered_data))), envir = env)
    mget(filtered_data$datanames(), envir = env)
  }
  get_filtered <- function(filtered_data) {
    shiny::isolate(sapply(filtered_data$datanames(), filtered_data$get_data, filtered = TRUE, simplify = FALSE))
  }
  expect_reproducible <- function(filtered_data) {
    testthat::expect_identical(get_filtered(filtered_data), eval_filter_expr(filtered_data))
  }
  # Data filtered by all filters except `sid`, as used by the filter counts.
  get_filtered_except <- function(filtered_data, dataname, sid) {
    dataset <- filtered_data$.__enclos_env__$private$get_filtered_dataset(dataname)
    shiny::isolate(dataset$.__enclos_env__$private$data_filtered_fun(sid))
  }
  # Records the arguments of each call to a `dplyr` function.
  local_record_calls <- function(name, record = function(...) TRUE, env = parent.frame()) {
    calls <- new.env()
    calls$args <- list()
    fun <- getExportedValue("dplyr", name)
    mock <- function(...) {
      calls$args <- c(calls$args, list(record(...)))
      fun(...)
    }
    testthat::local_mocked_bindings(!!name := mock, .package = "dplyr", .env = env)
    calls
  }

  testthat::it("generated code contains the join with the parent even without filters", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child, grandchild = grandchild), join_keys = jk)
    testthat::expect_identical(
      shiny::isolate(get_filter_expr(filtered_data)),
      paste(
        'child <- dplyr::semi_join(x = child, y = parent[, c("id"), drop = FALSE], by = c(pid = "id"))',
        'grandchild <- dplyr::semi_join(x = grandchild, y = child[, c("cid"), drop = FALSE], by = "cid")',
        sep = "\n"
      )
    )
  })

  testthat::it("are the unfiltered data when no ancestor is filtered", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child, grandchild = grandchild), join_keys = jk)
    testthat::expect_identical(
      get_filtered(filtered_data),
      list(parent = parent, child = child, grandchild = grandchild)
    )
    expect_reproducible(filtered_data)
  })

  testthat::it("are the data obtained with the generated code", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child, grandchild = grandchild), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(teal_slice("child", "x", selected = c(2, 6), keep_na = FALSE)))
    expect_reproducible(filtered_data)
    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = c("a", "b"))))
    expect_reproducible(filtered_data)
    testthat::expect_identical(nrow(shiny::isolate(filtered_data$get_data("grandchild"))), 4L)
    filtered_data$remove_filter_state(teal_slices(teal_slice("child", "x")))
    expect_reproducible(filtered_data)
    filtered_data$clear_filter_states()
    expect_reproducible(filtered_data)
  })

  testthat::it("are the data obtained with the generated code for custom expressions", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(
      teal_slice("parent", "a", selected = c("a", "b", "e")),
      teal_slice(dataname = "child", id = "custom", title = "above mean", expr = "x > mean(x, na.rm = TRUE)")
    ))
    expect_reproducible(filtered_data)
    testthat::expect_identical(shiny::isolate(filtered_data$get_data("child"))$cid, c(6L, 7L))
  })

  testthat::it("drop rows with keys missing in the parent, as the generated code", {
    child_orphan <- rbind(child, data.frame(cid = 11L, pid = 99L, x = 1L))
    filtered_data <- FilteredData$new(list(parent = parent, child = child_orphan), join_keys = jk)
    testthat::expect_identical(nrow(shiny::isolate(filtered_data$get_data("child"))), 10L)
    expect_reproducible(filtered_data)
    filtered_data$set_filter_state(teal_slices(teal_slice("child", "x", selected = c(1, 6), keep_na = FALSE)))
    expect_reproducible(filtered_data)
  })

  testthat::it("reset row names as the generated code", {
    filtered_data <- FilteredData$new(
      list(parent = parent[c(2, 1, 3:5), ], child = child[c(2, 1, 3:10), ]),
      join_keys = jk
    )
    expect_reproducible(filtered_data)
    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = letters[1:5])))
    expect_reproducible(filtered_data)
  })

  testthat::it("keep the class of tibbles and grouped data frames", {
    child_tbl <- dplyr::as_tibble(child)
    filtered_data <- FilteredData$new(list(parent = parent, child = child_tbl), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = c("a", "b"))))
    expect_reproducible(filtered_data)
    filtered_data <- FilteredData$new(list(parent = parent, child = dplyr::group_by(child_tbl, pid)), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = c("a", "b"))))
    expect_reproducible(filtered_data)
    filtered_data$set_filter_state(teal_slices(teal_slice("child", "x", selected = c(1, 6))))
    expect_reproducible(filtered_data)
    testthat::expect_s3_class(shiny::isolate(filtered_data$get_data("child")), "grouped_df")
    parent_grouped <- dplyr::group_by(dplyr::as_tibble(parent), a)
    filtered_data <- FilteredData$new(list(parent = parent_grouped, child = child), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(
      teal_slice(dataname = "parent", id = "custom", title = "first in group", expr = "id == min(id)"),
      teal_slice("child", "x", selected = c(1, 6))
    ))
    expect_reproducible(filtered_data)
  })

  testthat::it("raise the error of the generated code when the keys cannot be joined", {
    child_chr <- transform(child, pid = as.character(pid))
    filtered_data <- FilteredData$new(list(parent = parent, child = child_chr), join_keys = jk)
    testthat::expect_error(shiny::isolate(filtered_data$get_data("child")), "Filter call execution failed")
  })

  testthat::it("join the dataset only once per change of the parent filter, on the keys only", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child), join_keys = jk)
    joins <- local_record_calls("semi_join", function(x, ...) colnames(x))
    change_child_filter <- function() {
      for (upper in 4:6) {
        filtered_data$set_filter_state(teal_slices(teal_slice("child", "x", selected = c(1, upper))))
        shiny::isolate(filtered_data$get_data("child"))
      }
    }

    shiny::isolate(filtered_data$get_data("child"))
    testthat::expect_length(joins$args, 1L)
    change_child_filter()
    testthat::expect_length(joins$args, 1L)

    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = c("a", "b"))))
    shiny::isolate(filtered_data$get_data("child"))
    testthat::expect_length(joins$args, 2L)
    change_child_filter()
    testthat::expect_length(joins$args, 2L)

    testthat::expect_false(any(vapply(joins$args, function(x) "x" %in% x, logical(1))))
    expect_reproducible(filtered_data)
  })

  testthat::it("evaluate each filter condition once, also for the filter counts", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(
      teal_slice("child", "x", selected = c(2, 8), keep_na = FALSE),
      teal_slice("child", "cid", selected = c(1, 9))
    ))
    conditions <- local_record_calls("mutate", function(.data, ...) {
      quosures <- rlang::enquos(...)
      vapply(quosures[startsWith(names(quosures), ".teal_slice_condition")], rlang::quo_text, character(1))
    })
    # Conditions on the child columns only.
    evaluated <- function() grep("\\b(x|cid)\\b", unlist(conditions$args), value = TRUE)

    shiny::isolate(filtered_data$get_data("child"))
    testthat::expect_true(any(grepl("\\bx\\b", evaluated())) && any(grepl("cid", evaluated())))
    n_evaluated <- length(evaluated())
    get_filtered_except(filtered_data, "child", "child x")
    get_filtered_except(filtered_data, "child", "child cid")
    testthat::expect_length(evaluated(), n_evaluated)

    filtered_data$set_filter_state(teal_slices(teal_slice("child", "cid", selected = c(2, 9))))
    shiny::isolate(filtered_data$get_data("child"))
    new_conditions <- evaluated()[-seq_len(n_evaluated)]
    testthat::expect_gt(length(new_conditions), 0L)
    testthat::expect_true(all(grepl("cid", new_conditions)))

    n_evaluated <- length(evaluated())
    filtered_data$set_filter_state(teal_slices(teal_slice("parent", "a", selected = c("a", "b"))))
    shiny::isolate(filtered_data$get_data("child"))
    testthat::expect_length(evaluated(), n_evaluated)
    expect_reproducible(filtered_data)
  })

  testthat::it("are not recalculated when only a sibling dataset is filtered", {
    filtered_data <- FilteredData$new(list(parent = parent, child = child, sibling = sibling), join_keys = jk)
    filtered_data$set_filter_state(teal_slices(
      teal_slice("parent", "a", selected = c("a", "b", "c")),
      teal_slice("sibling", "z", selected = c(2, 8))
    ))
    shiny::isolate(filtered_data$get_data("sibling"))
    joins <- local_record_calls("semi_join")
    conditions <- local_record_calls("mutate")
    slices <- local_record_calls("dplyr_row_slice")

    filtered_data$set_filter_state(teal_slices(teal_slice("child", "x", selected = c(2, 6))))
    shiny::isolate(filtered_data$get_data("sibling"))
    testthat::expect_length(c(joins$args, conditions$args, slices$args), 0L)

    shiny::isolate(filtered_data$get_data("child"))
    testthat::expect_gt(length(c(joins$args, conditions$args, slices$args)), 0L)
    expect_reproducible(filtered_data)
  })
})

# get_filter_state ----
testthat::test_that("get_filter_state returns `teal_slices` with features identical to those in input", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))

  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length",
      choices = c(4.3, 7.9), selected = c(5.1, 6.4),
      keep_na = FALSE, keep_inf = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), selected = c("setosa", "versicolor"),
      keep_na = FALSE
    ),
    teal_slice(
      dataname = "mtcars", varname = "cyl",
      choices = c("4", "6", "8"), selected = c("4", "6"),
      keep_na = FALSE, keep_inf = FALSE
    ),
    count_type = "none",
    include_varnames = list(mtcars = "cyl"),
    exclude_varnames = list(iris = c("Petal.Length", "Petal.Width"))
  )

  datasets$set_filter_state(state = fs)

  fs_out <- unname(shiny::isolate(datasets$get_filter_state()))

  expect_identical_slices(fs, fs_out)
})

# format ----
testthat::test_that("format returns properly formatted string representing `teal_slices` with class header", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))

  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length",
      choices = c(4.3, 7.9), selected = c(5.1, 6.4),
      keep_na = FALSE, keep_inf = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), multiple = TRUE, selected = c("setosa", "versicolor"),
      keep_na = FALSE
    ),
    teal_slice(
      dataname = "mtcars", varname = "cyl",
      choices = c("4", "6", "8"), multiple = TRUE, selected = c("4", "6"),
      keep_na = FALSE, keep_inf = FALSE
    ),
    count_type = "none",
    include_varnames = list(mtcars = "cyl"),
    exclude_varnames = list(iris = c("Petal.Length", "Petal.Width"))
  )

  datasets$set_filter_state(state = fs)

  testthat::expect_identical(
    shiny::isolate(datasets$format()),
    paste0("FilteredData:\n", format(fs))
  )
  testthat::expect_identical(
    shiny::isolate(datasets$format(show_all = TRUE)),
    paste0("FilteredData:\n", format(fs, show_all = TRUE))
  )
  testthat::expect_identical(
    shiny::isolate(datasets$format(trim_lines = FALSE)),
    paste0("FilteredData:\n", format(fs, trim_lines = FALSE))
  )
  testthat::expect_identical(
    shiny::isolate(datasets$format(show_all = TRUE, trim_lines = FALSE)),
    paste0("FilteredData:\n", format(fs, show_all = TRUE, trim_lines = FALSE))
  )
})

testthat::test_that("format lists unfiltered datasets at the end of the output", {
  datasets <- FilteredData$new(list(iris = iris, letters = letters, mtcars = mtcars))

  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Species",
      choices = c("setosa", "versicolor", "virginica"), multiple = TRUE, selected = c("setosa", "versicolor"),
      keep_na = FALSE
    ),
    teal_slice(
      dataname = "mtcars", varname = "cyl",
      choices = c("4", "6", "8"), multiple = TRUE, selected = c("4", "6"),
      keep_na = FALSE, keep_inf = FALSE
    ),
    count_type = "none",
    include_varnames = list(mtcars = "cyl"),
    exclude_varnames = list(iris = c("Petal.Length", "Petal.Width"))
  )

  datasets$set_filter_state(fs)

  state_fmt <- shiny::isolate(format(datasets$get_filter_state()))

  testthat::expect_identical(
    shiny::isolate(datasets$format()),
    paste0("FilteredData:\n", state_fmt, "\n - unfiltered dataset:\t\"letters\":   character")
  )
})

# remove_filter_state ----
testthat::test_that("remove_filter_state removes states specified by `teal_slices", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "disp", keep_na = FALSE, keep_inf = FALSE)
  )
  datasets$set_filter_state(state = fs)
  datasets$remove_filter_state(
    teal_slices(
      teal_slice(dataname = "iris", varname = "Sepal.Length"),
      teal_slice(dataname = "mtcars", varname = "cyl"),
      teal_slice(dataname = "mtcars", varname = "disp")
    )
  )
  testthat::expect_identical(
    shiny::isolate(unique(unlist(lapply(datasets$get_filter_state(), "[[", "varname")))),
    "Species"
  )
})

testthat::test_that("remove_filter_state does not remove anchored filters", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4),
      keep_na = FALSE, keep_inf = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"),
      keep_na = FALSE, anchored = TRUE
    ),
    teal_slice(
      dataname = "iris", varname = "Sepal.Width", selected = c(2.5, 3.3),
      keep_na = FALSE, keep_inf = FALSE, anchored = TRUE
    )
  )
  datasets$set_filter_state(state = fs)
  datasets$remove_filter_state(fs)

  testthat::expect_length(shiny::isolate(datasets$get_filter_state()), 2)
  testthat::expect_true(
    shiny::isolate(unique(unlist(lapply(datasets$get_filter_state(), "[[", "anchored"))))
  )
})


# clear_filter_states ----
testthat::test_that("clear_filter_states removes all filters of all datasets in FilteredData", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "disp", keep_na = FALSE, keep_inf = FALSE)
  )
  datasets$set_filter_state(state = fs)
  datasets$clear_filter_states()

  testthat::expect_s3_class(shiny::isolate(datasets$get_filter_state()), "teal_slices")
  testthat::expect_length(shiny::isolate(datasets$get_filter_state()), 0)
})

testthat::test_that("clear_filter_states removes filters of desired dataset only", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = TRUE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "disp", keep_na = FALSE, keep_inf = FALSE)
  )
  datasets$set_filter_state(state = fs)
  datasets$clear_filter_states(datanames = "iris")

  testthat::expect_identical(
    shiny::isolate(unique(vapply(datasets$get_filter_state(), "[[", character(1L), "dataname"))),
    "mtcars"
  )
})

testthat::test_that("clear_filter_states does not remove anchored filters", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(
      dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4),
      keep_na = FALSE, keep_inf = FALSE
    ),
    teal_slice(
      dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"),
      keep_na = FALSE, anchored = TRUE
    ),
    teal_slice(
      dataname = "iris", varname = "Sepal.Width", selected = c(2.5, 3.3),
      keep_na = FALSE, keep_inf = FALSE, anchored = TRUE
    )
  )
  datasets$set_filter_state(state = fs)
  datasets$clear_filter_states()

  testthat::expect_length(shiny::isolate(datasets$get_filter_state()), 2)
  testthat::expect_true(
    shiny::isolate(unique(unlist(lapply(datasets$get_filter_state(), "[[", "anchored"))))
  )
})

# get_filter_overview ----
testthat::test_that("get_filter_overview checks arguments", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  testthat::expect_no_error(shiny::isolate(datasets$get_filter_overview("iris")))
  testthat::expect_no_error(shiny::isolate(datasets$get_filter_overview("mtcars")))
  testthat::expect_error(
    shiny::isolate(datasets$get_filter_overview()), "argument \"datanames\" is missing, with no default"
  )
  testthat::expect_error(shiny::isolate(datasets$get_filter_overview("AA")))
  testthat::expect_error(shiny::isolate(datasets$get_filter_overview("")))
  testthat::expect_error(shiny::isolate(datasets$get_filter_overview(23)))
})

testthat::test_that("get_filter_overview returns overview data.frame with obs counts if the keys are not specified", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  testthat::expect_equal(
    shiny::isolate(datasets$get_filter_overview(datasets$datanames())),
    data.frame(
      dataname = c("iris", "mtcars"),
      obs = c(150, 32),
      obs_filtered = c(150, 32)
    )
  )
})

testthat::test_that("get_filter_overview returns overview data.frame with filtered counts", {
  datasets <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  datasets$set_filter_state(
    teal_slices(
      teal_slice(
        dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 5.1),
        keep_na = TRUE, keep_inf = FALSE
      ),
      teal_slice(
        dataname = "mtcars", varname = "cyl", selected = 6,
        keep_na = FALSE, keep_inf = FALSE
      )
    )
  )

  testthat::expect_equal(
    shiny::isolate(datasets$get_filter_overview(datasets$datanames())),
    data.frame(
      dataname = c("iris", "mtcars"),
      obs = c(150, 32),
      obs_filtered = c(9, 7)
    )
  )
})

testthat::test_that("get_filter_overview return counts based on reactive filtering by ancestors", {
  join_keys <- teal.data::join_keys(
    teal.data::join_key("parent", "child", c("id" = "id")),
    teal.data::join_key("child", "grandchild", c("id" = "id"))
  )
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  filtered_data <- FilteredData$new(
    list(grandchild = head(iris2), child = head(iris2), parent = head(iris2)),
    join_keys = join_keys
  )
  filtered_data$set_filter_state(
    teal_slices(teal_slice(dataname = "parent", varname = "id", selected = c(1, 2)))
  )
  testthat::expect_equal(
    shiny::isolate(filtered_data$get_filter_overview(c("child", "parent"))),
    data.frame(
      dataname = c("child", "parent"),
      obs = c(6, 6),
      obs_filtered = c(2, 2),
      subjects = c(6, NA),
      subjects_filtered = c(2, NA)
    )
  )
})

testthat::test_that("get_filter_overview keeps unfiltered counts of child after ancestor filter change", {
  join_keys_datasets <- teal.data::join_keys(teal.data::join_key("parent", "child", c("id" = "id")))
  iris2 <- transform(iris, id = seq_len(nrow(iris)))
  filtered_data <- FilteredData$new(
    list(child = head(iris2), parent = head(iris2)),
    join_keys = join_keys_datasets
  )
  numbers_dataframe <- data.frame(dataname = "child", obs = 6, obs_filtered = 6, subjects = 6, subjects_filtered = 6)
  testthat::expect_equal(
    shiny::isolate(filtered_data$get_filter_overview("child")),
    numbers_dataframe
  )
  filtered_data$set_filter_state(
    teal_slices(teal_slice(dataname = "parent", varname = "id", selected = c(1, 2)))
  )
  numbers_filtered_dataframe <- data.frame(
    dataname = "child", obs = 6,
    obs_filtered = 2, subjects = 6, subjects_filtered = 2
  )
  testthat::expect_equal(
    shiny::isolate(filtered_data$get_filter_overview("child")),
    numbers_filtered_dataframe
  )
})

testthat::describe("srv_overview", {
  it("srv_overview produces table with filtered counts of non-relational datasets", {
    filtered_data <- init_filtered_data(x = list(iris = iris, mtcars = mtcars))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", varname = "Species", selected = "setosa"),
        teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6))
      )
    )
    shiny::testServer(
      filtered_data$srv_overview,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        testthat::expect_identical(
          as.character(output$table$html) %>%
            rvest::read_html() %>%
            rvest::html_table(header = TRUE) %>%
            as.data.frame(check.names = FALSE),
          data.frame(
            `Data Name` = c("iris", "mtcars"),
            `Obs` = c("50/150", "18/32"),
            check.names = FALSE
          )
        )
      }
    )
  })

  it("srv_overview produces table with filtered counts of relational datasets", {
    parent <- data.frame(id = seq_len(5), a = letters[seq_len(5)])
    child <- data.frame(id = seq_len(10), parent_id = rep(seq_len(5), each = 2), b = LETTERS[seq_len(10)])

    filtered_data <- init_filtered_data(
      x = list(parent = parent, child = child),
      join_keys = teal.data::join_keys(
        teal.data::join_key("parent", "parent", "id"),
        teal.data::join_key("child", "child", "id"),
        teal.data::join_key("parent", "child", c(id = "parent_id"))
      )
    )
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "parent", varname = "a", selected = c("a", "b", "c"))
      )
    )
    shiny::testServer(
      filtered_data$srv_overview,
      args = list(id = "test", active_datanames = reactive(c("parent", "child"))),
      expr = {
        testthat::expect_identical(
          as.character(output$table$html) %>%
            rvest::read_html() %>%
            rvest::html_table(header = TRUE) %>%
            as.data.frame(check.names = FALSE),
          data.frame(
            `Data Name` = c("parent", "child"),
            Obs = c("3/5", "6/10"),
            Subjects = c("3/5", "3/5"),
            check.names = FALSE
          )
        )
      }
    )
  })

  it("srv_overview produces table with popover information for unsupported dataset class", {
    filtered_data <- init_filtered_data(x = list(iris = iris, test = structure(1L, class = "testing-class")))
    shiny::testServer(
      filtered_data$srv_overview,
      args = list(id = "test", active_datanames = reactive(c("iris", "test"))),
      expr = {
        testthat::expect_identical(
          as.character(output$table$html) %>%
            rvest::read_html() %>%
            rvest::html_nodes(xpath = "//td[i[@title='Unsupported dataset']]") %>%
            rvest::html_text() %>%
            trimws(),
          "test"
        )
      }
    )
  })

  it("srv_overview returns NULL when active_dataset returns nothing", {
    filtered_data <- init_filtered_data(x = list(iris = iris, mtcars = mtcars))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", varname = "Species", selected = "setosa"),
        teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6))
      )
    )
    shiny::testServer(
      filtered_data$srv_overview,
      args = list(id = "test", active_datanames = reactive(character(0))),
      expr = {
        testthat::expect_null(output$table)
      }
    )
  })
})


# active_datanames ----
testthat::test_that("active_datanames fails if returns dataname which isn't a subset of available datanames", {
  filtered_data <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  shiny::testServer(
    filtered_data$srv_filter_panel,
    args = list(active_datanames = function() c("iris", "idontexist")),
    expr = {
      testthat::expect_error(active_datanames_resolved())
    }
  )
})

# srv_active ----
testthat::test_that("srv_active - output$teal_filters_count returns (reactive) number of current filters applied", {
  filtered_data <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = TRUE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "disp", keep_na = FALSE, keep_inf = FALSE)
  )
  filtered_data$set_filter_state(fs)
  shiny::testServer(
    filtered_data$srv_active,
    expr = {
      testthat::expect_identical(output$teal_filters_count, "4 filters applied across datasets")
    }
  )
})

testthat::test_that("srv_active - clicking remove_all button clears filters", {
  filtered_data <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  fs <- teal_slices(
    teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.1, 6.4), keep_na = TRUE, keep_inf = FALSE),
    teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor"), keep_na = FALSE),
    teal_slice(dataname = "mtcars", varname = "cyl", selected = c(4, 6), keep_na = FALSE, keep_inf = FALSE),
    teal_slice(dataname = "mtcars", varname = "disp", keep_na = FALSE, keep_inf = FALSE)
  )
  filtered_data$set_filter_state(fs)
  shiny::testServer(
    filtered_data$srv_active,
    expr = {
      session$setInputs(remove_all_filters = TRUE)
      testthat::expect_s3_class(filtered_data$get_filter_state(), "teal_slices")
      testthat::expect_length(filtered_data$get_filter_state(), 0)
    }
  )
})


test_class <- R6::R6Class(
  classname = "test_class",
  inherit = FilteredData,
  public = list(
    srv_available_filters = function(id) {
      private$srv_available_filters(id)
    },
    ui_available_filters = function(id) {
      private$ui_available_filters(id)
    }
  )
)
datasets <- test_class$new(list(iris = iris))
fs <- teal_slices(
  teal_slice(dataname = "iris", varname = "Sepal.Length", anchored = TRUE),
  teal_slice(dataname = "iris", varname = "Sepal.Width", fixed = TRUE),
  teal_slice(dataname = "iris", varname = "Petal.Length"),
  teal_slice(dataname = "iris", varname = "Petal.Width"),
  teal_slice(dataname = "iris", varname = "Petal.Width", id = "duplicated"),
  teal_slice(dataname = "iris", title = "test", id = "test", expr = "!is.na(Species)")
)
fs_rv <- shiny::reactiveVal(fs)
datasets$set_available_teal_slices(shiny::reactive(fs_rv()))
datasets$set_filter_state(fs[1:2])
shiny::testServer(
  datasets$srv_available_filters,
  expr = {
    testthat::test_that("slices_interactive() reactive returns interactive filters", {
      expect_identical_slices(slices_interactive(), fs[c(1, 3, 4, 5)])
    })
    testthat::test_that("slices_fixed() reactive returns fixed filters and teal_slice_expr", {
      expect_identical_slices(slices_fixed(), fs[c(2, 6)])
    })

    testthat::test_that("FilteredData$srv_available_slices new state in external list reflected in available slices", {
      species_slice <- teal_slice(dataname = "iris", varname = "Species")
      fs_rv(c(fs_rv(), teal_slices(species_slice)))
      testthat::expect_identical(
        available_slices_id(),
        c(
          "iris Sepal.Length", "iris Sepal.Width", "iris Petal.Length",
          "iris Petal.Width", "duplicated", "test", "iris Species"
        )
      )
    })

    testthat::test_that("active_slices_id returns list of currently active filters", {
      testthat::expect_identical(active_slices_id(), c("iris Sepal.Length", "iris Sepal.Width"))
    })

    testthat::test_that("FilteredData$srv_available_slices changing input values de/activate states", {
      session$setInputs(available_slices_id = c("iris Sepal.Length", "iris Sepal.Width"))
      session$setInputs(available_slices_id = c("iris Sepal.Length"))
      testthat::expect_identical(active_slices_id(), c("iris Sepal.Length"))

      session$setInputs(available_slices_id = c("iris Sepal.Length", "iris Sepal.Width", "iris Species"))
      testthat::expect_identical(active_slices_id(), c("iris Sepal.Length", "iris Sepal.Width", "iris Species"))
    })

    testthat::test_that("FilteredData$srv_available_slices deactivating all keeps anchored states", {
      session$setInputs(available_slices_id = NULL)
      testthat::expect_identical(active_slices_id(), "iris Sepal.Length")
    })

    testthat::test_that("duplicated_slice_references() returns character(0) if none of duplicated filters is active", {
      session$setInputs(available_slices_id = "Sepal.Length")
      testthat::expect_identical(duplicated_slice_references(), character(0))
    })

    testthat::test_that(
      "duplicated_slice_references() returns variable reference when any of duplicated filters is on",
      {
        session$setInputs(available_slices_id = "duplicated")
        testthat::expect_identical(duplicated_slice_references(), "iris Petal.Width")
      }
    )
  }
)


testthat::describe("test FilterState server", {
  it("input$back restores previous filter selection", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "versicolor"))
        )
        session$flushReact()
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa"))
        )
        session$flushReact()
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          "setosa"
        )
        session$setInputs(`iris-filter-iris_Species-back` = 1L)
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          "versicolor"
        )
      }
    )
  })

  it("input$reset restores initial filter selection", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "versicolor"))
        )
        session$flushReact()
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa"))
        )
        session$flushReact()
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "virginica"))
        )
        session$flushReact()

        session$setInputs(`iris-filter-iris_Species-reset` = 1L)
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          "versicolor"
        )
      }
    )
  })

  it("input$remove removes filter from states", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species"))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        session$setInputs(`iris-filter-iris_Species-remove` = 1L)
        testthat::expect_length(get_filter_state(filtered_data), 0)
      }
    )
  })

  it("setting input$keep_na-value reflects in filter-state", {
    filtered_data <- init_filtered_data(x = list(iris = within(iris, Species[1] <- NA))) # nolint: object_name_linter
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", keep_na = FALSE))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        session$setInputs(`iris-filter-iris_Species-inputs-keep_na-value` = FALSE)
        testthat::expect_false(get_filter_state(filtered_data)[[1]]$keep_na)
      }
    )
  })
})


testthat::describe("test ChoicesFilterState server", {
  it("summary displays selected choices as text", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = c("setosa", "versicolor")))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        testthat::expect_identical(
          as.character(output$`iris-filter-iris_Species-summary-summary`$html) %>%
            rvest::read_html() %>%
            rvest::html_text() %>%
            trimws(),
          "setosa, versicolor"
        )
      }
    )
  })

  it("summary displays 'n levels selected' when selected exceeds 40 characters", {
    filtered_data <- init_filtered_data(x = list(mtcars = within(mtcars, model <- rownames(mtcars))))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "mtcars", varname = "model"))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        testthat::expect_identical(
          as.character(output$`mtcars-filter-mtcars_model-summary-summary`$html) %>%
            rvest::read_html() %>%
            rvest::html_text() %>%
            trimws(),
          "32 levels selected"
        )
      }
    )
  })

  it("summary displays 'no selection' when nothing is selected", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = character(0), multiple = TRUE))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        testthat::expect_identical(
          as.character(output$`iris-filter-iris_Species-summary-summary`$html) %>%
            rvest::read_html() %>%
            rvest::html_text() %>%
            trimws(),
          "no selection"
        )
      }
    )
  })

  it("setting input$selection changes filter state (radioButton)", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species"))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        session$setInputs(`iris-filter-iris_Species-inputs-selection` = "setosa")
        session$setInputs(`iris-filter-iris_Species-inputs-selection_open` = FALSE)

        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          "setosa"
        )
      }
    )
  })

  it("setting input$selection changes filter state (pickerInput)", {
    withr::with_options(
      list("teal.threshold_slider_vs_checkboxgroup" = 1L), # when length(choices) < 1 then radio-button
      {
        filtered_data <- init_filtered_data(x = list(iris = iris))
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species"))
        )
        shiny::testServer(
          filtered_data$srv_active,
          args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
          expr = {
            session$flushReact()
            session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("setosa", "versicolor"))
            session$setInputs(`iris-filter-iris_Species-inputs-selection_open` = FALSE)

            testthat::expect_identical(
              get_filter_state(filtered_data)[[1]]$selected,
              c("setosa", "versicolor")
            )
          }
        )
      }
    )
  })

  it("setting input$selection has no effect on filter state when fixed = TRUE", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", fixed = TRUE))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("setosa", "versicolor", "virginica"))
        session$setInputs(`iris-filter-iris_Species-inputs-selection_open` = FALSE)

        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          c("setosa", "versicolor", "virginica")
        )
      }
    )
  })

  it("setting many input$selection when multiple = FALSE is ignored with warning (radioInput)", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa", multiple = FALSE))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        testthat::expect_warning(
          session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("setosa", "versicolor", "virginica")),
          "is not a vector of length one. Maintaining previous selection."
        )
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          "setosa"
        )
      }
    )
  })

  it("setting many input$selection when multiple = FALSE is ignored with warning (pickerInput)", {
    withr::with_options(
      list("teal.threshold_slider_vs_checkboxgroup" = 1L), # when length(choices) < 1 then radio-button
      {
        filtered_data <- init_filtered_data(x = list(iris = iris))
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = "setosa", multiple = FALSE))
        )
        shiny::testServer(
          filtered_data$srv_active,
          args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
          expr = {
            session$flushReact()
            session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("setosa", "versicolor", "virginica"))
            testthat::expect_warning(
              session$setInputs(`iris-filter-iris_Species-inputs-selection_open` = FALSE),
              "is not a vector of length one. Maintaining previous selection."
            )
            testthat::expect_identical(
              get_filter_state(filtered_data)[[1]]$selected,
              "setosa"
            )
          }
        )
      }
    )
  })

  it("input$selection reported in the order of choices does not change selected (checkboxGroupInput)", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = c("virginica", "versicolor")))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        # The browser reports checked values in the order of the choices, not of `selected`.
        session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("versicolor", "virginica"))
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          c("virginica", "versicolor")
        )
      }
    )
  })

  it("input$selection reported in the order of choices does not add an entry to the history", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = c("virginica", "versicolor")))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("versicolor", "virginica"))
        session$setInputs(`iris-filter-iris_Species-inputs-selection` = "setosa")
        session$setInputs(`iris-filter-iris_Species-back` = 1L)
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          c("virginica", "versicolor")
        )
      }
    )
  })

  it("input$selection reported in the order of choices does not change selected (pickerInput)", {
    withr::with_options(
      list("teal.threshold_slider_vs_checkboxgroup" = 1L), # when length(choices) > 1 then pickerInput
      {
        filtered_data <- init_filtered_data(x = list(iris = iris))
        set_filter_state(
          filtered_data,
          teal_slices(teal_slice(dataname = "iris", varname = "Species", selected = c("virginica", "versicolor")))
        )
        shiny::testServer(
          filtered_data$srv_active,
          args = list(id = "test", active_datanames = reactive("iris")),
          expr = {
            session$flushReact()
            session$setInputs(`iris-filter-iris_Species-inputs-selection` = c("versicolor", "virginica"))
            session$setInputs(`iris-filter-iris_Species-inputs-selection_open` = FALSE)
            testthat::expect_identical(
              get_filter_state(filtered_data)[[1]]$selected,
              c("virginica", "versicolor")
            )
          }
        )
      }
    )
  })
})


testthat::describe("test LogicalFilterState server", {
  it("input$selection reported in the order of choices does not change selected (checkboxGroupInput)", {
    filtered_data <- init_filtered_data(x = list(df = data.frame(lgl = c(TRUE, FALSE, TRUE))))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "df", varname = "lgl", selected = c(FALSE, TRUE), multiple = TRUE))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("df")),
      expr = {
        session$flushReact()
        session$setInputs(`df-filter-df_lgl-inputs-selection` = c("TRUE", "FALSE"))
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          c(FALSE, TRUE)
        )
      }
    )
  })
})


testthat::describe("test DatetimeFilterState server", {
  posixct <- as.POSIXct("2000-01-01 12:00:00", tz = "GMT") + 0:9

  it("set_filter_state with out of order selected resets selection to the full range", {
    filtered_data <- init_filtered_data(x = list(df = data.frame(dt = posixct)))
    testthat::expect_warning(
      set_filter_state(
        filtered_data,
        teal_slices(teal_slice(dataname = "df", varname = "dt", selected = posixct[c(7, 3)]))
      ),
      "is set after"
    )
    testthat::expect_equal(shiny::isolate(get_filter_state(filtered_data)[[1]]$selected), range(posixct))
  })

  it("input$selection_start after the end date is ignored", {
    filtered_data <- init_filtered_data(x = list(df = data.frame(dt = posixct)))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "df", varname = "dt", selected = posixct[c(3, 7)]))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("df")),
      expr = {
        session$flushReact()
        session$setInputs(`df-filter-df_dt-inputs-selection_start` = posixct[9])
        testthat::expect_equal(get_filter_state(filtered_data)[[1]]$selected, posixct[c(3, 7)])
      }
    )
  })

  it("input$selection_end before the start date is ignored", {
    filtered_data <- init_filtered_data(x = list(df = data.frame(dt = posixct)))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "df", varname = "dt", selected = posixct[c(3, 7)]))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("df")),
      expr = {
        session$flushReact()
        session$setInputs(`df-filter-df_dt-inputs-selection_end` = posixct[1])
        testthat::expect_equal(get_filter_state(filtered_data)[[1]]$selected, posixct[c(3, 7)])
      }
    )
  })
})


testthat::describe("test DateFilterState server", {
  it("summary displays selected date-range as text", {
    filtered_data <- init_filtered_data(x = list(iris = within(iris, date <- as.Date(seq_len(150)))))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "date", selected = c("1970-01-02", "1970-01-30")))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()
        testthat::expect_match(
          as.character(output$`iris-filter-iris_date-summary-summary`$html) %>%
            rvest::read_html() %>%
            rvest::html_text() %>%
            trimws(),
          "1970-01-02.+1970-01-30"
        )
      }
    )
  })

  it("setting input changes filter state $selected", {
    filtered_data <- init_filtered_data(x = list(iris = within(iris, date <- as.Date(seq_len(150)))))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "date"))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive(c("iris", "mtcars"))),
      expr = {
        session$flushReact()

        session$setInputs(`iris-filter-iris_date-inputs-selection` = c("1970-01-02", "1970-01-30"))
        testthat::expect_identical(
          get_filter_state(filtered_data)[[1]]$selected,
          as.Date(c("1970-01-02", "1970-01-30"))
        )
      }
    )
  })
})


testthat::describe("test RangeFilterState", {
  it("summary displays selected numeric-range as text", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    set_filter_state(
      filtered_data,
      teal_slices(teal_slice(dataname = "iris", varname = "Sepal.Length", selected = c(5.0, 6.0)))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_match(
          as.character(output$`iris-filter-iris_Sepal_Length-summary-summary`$html) %>%
            rvest::read_html() %>%
            rvest::html_text() %>%
            trimws(),
          "^5.+6$"
        )
      }
    )
  })
})


testthat::describe("test FilterStateExpr server", {
  it("summary displays expression as text", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", id = "test_expr", title = "Custom filter", expr = "Species == 'setosa'")
      )
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_identical(
          as.character(output$`iris-filter-test_expr-summary-summary`$html),
          "Species == 'setosa'"
        )
      }
    )
  })

  it("input$remove removes filter from states", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", id = "test_expr", title = "Custom filter", expr = "Species == 'setosa'")
      )
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_length(filtered_data$get_filter_state(), 1)
        session$setInputs(`iris-filter-test_expr-remove` = 1L)
        testthat::expect_length(filtered_data$get_filter_state(), 0)
      }
    )
  })

  it("input$remove has no effect when filter is anchored", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(
          dataname = "iris", id = "test_expr", title = "Custom filter",
          expr = "Species == 'setosa'", anchored = TRUE
        )
      )
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_length(filtered_data$get_filter_state(), 1)
        # The remove button should not exist for anchored filters, so this won't do anything
        testthat::expect_length(filtered_data$get_filter_state(), 1)
      }
    )
  })

  it("multiple FilterStateExpr filters can coexist for the same varname", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", id = "expr1", title = "Filter 1", expr = "Species == 'setosa'"),
        teal_slice(
          dataname = "iris", id = "expr2", title = "Filter 2",
          expr = "Species %in% c('setosa', 'versicolor')"
        )
      )
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_length(filtered_data$get_filter_state(), 2)
        testthat::expect_identical(filtered_data$get_filter_state()[[1]]$expr, "Species == 'setosa'")
        testthat::expect_identical(
          filtered_data$get_filter_state()[[2]]$expr, "Species %in% c('setosa', 'versicolor')"
        )
      }
    )
  })

  it("FilterStateExpr can be mixed with other FilterState types", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(
        teal_slice(dataname = "iris", varname = "Species", selected = "setosa"),
        teal_slice(dataname = "iris", id = "expr1", title = "Custom", expr = "Sepal.Length > 5")
      )
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        testthat::expect_length(filtered_data$get_filter_state(), 2)
        # First is ChoicesFilterState
        testthat::expect_identical(filtered_data$get_filter_state()[[1]]$varname, "Species")
        # Second is FilterStateExpr
        testthat::expect_identical(filtered_data$get_filter_state()[[2]]$expr, "Sepal.Length > 5")
      }
    )
  })

  it("FilterStateExpr is executed and produces filtered data", {
    filtered_data <- init_filtered_data(x = list(iris = iris))
    filtered_data$set_filter_state(
      teal_slices(teal_slice(dataname = "iris", id = "expr1", title = "Setosa only", expr = "Species == 'setosa'"))
    )
    shiny::testServer(
      filtered_data$srv_active,
      args = list(id = "test", active_datanames = reactive("iris")),
      expr = {
        session$flushReact()
        filtered_iris <- filtered_data$get_data("iris", filtered = TRUE)
        testthat::expect_identical(filtered_iris, subset(iris, Species == "setosa"))
      }
    )
  })
})

# ui_active ----
testthat::test_that("ui_active returns an accordion panel with expected structure", {
  filtered_data <- FilteredData$new(list(iris = iris))
  ui_html <- as.character(
    shiny::isolate(filtered_data$ui_active("test"))
  )
  testthat::expect_match(ui_html, "Filter Data", fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-filter_active_vars_contents"', fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-remove_all_filters_ui"', fixed = TRUE)
  testthat::expect_match(ui_html, "filters_active_count.*display: none")
})

testthat::test_that("ui_active renders a dataset-level active filter panel for each dataname", {
  filtered_data <- FilteredData$new(list(iris = iris, mtcars = mtcars))
  ui_html <- as.character(
    shiny::isolate(filtered_data$ui_active("test", active_datanames = function() c("iris", "mtcars")))
  )
  testthat::expect_match(ui_html, 'id="test-iris-container"', fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-mtcars-container"', fixed = TRUE)
})

# ui_overview ----
testthat::test_that("ui_overview returns an accordion panel with expected structure", {
  filtered_data <- FilteredData$new(list(iris = iris))
  ui_html <- as.character(
    shiny::isolate(filtered_data$ui_overview("test"))
  )
  testthat::expect_match(ui_html, "Active Filter Summary", fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-main_filter_accordion"', fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-filters_overview_contents"', fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-table"', fixed = TRUE)
})

# ui_available_filters ----
testthat::test_that("ui_available_filters renders the expected structural elements", {
  filtered_data <- FilteredData$new(list(iris = iris))
  ui_html <- as.character(
    shiny::isolate(
      filtered_data$.__enclos_env__$private$ui_available_filters("test")
    )
  )
  testthat::expect_match(ui_html, 'id="test-available_menu"', fixed = TRUE)
  testthat::expect_match(ui_html, "bi-plus-square", fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-checkbox"', fixed = TRUE)
  testthat::expect_match(ui_html, 'id="test-show".*available-menu')
})

test_that("Order of filters is respected", {
  fd <- init_filtered_data(list(i = iris))
  filter1 <- teal_slices(
    teal_slice("i", "Species", selected = c("virginica", "versicolor"))
  )
  filter2 <- teal_slices(
    teal_slice("i", "Species", selected = c("versicolor", "virginica"))
  )

  fd$set_filter_state(filter1)
  order1 <- isolate(fd$get_call("i"))$filter
  overview1 <- isolate(fd$get_filter_overview("i"))
  fd$set_filter_state(filter2)
  order2 <- isolate(fd$get_call("i"))$filter
  overview2 <- isolate(fd$get_filter_overview("i"))
  expect_true(identical(overview1, overview2))
  expect_false(identical(order1, order2))
})


test_that("keeps type even after merging keys, #527", {
  td <- teal.data::teal_data(join_keys = teal.data::join_keys(teal.data::join_key("d1", "d2", c("pk" = "id")))) |>
    within(d1 <- data.frame(id = 1:5, pk = c(2, 3, 2, 1, 4), val = 1:5)) |>
    within(d2 <- data.frame(id = 1:5, value = 1:5))

  datasets <- init_filtered_data(
    x = sapply(c("d1", "d2"), function(dn) td[[dn]], simplify = FALSE),
    join_keys = teal.data::join_keys(td)
  )

  unfiltered <- shiny::isolate(datasets$get_data("d2", filtered = FALSE))
  filtered <- shiny::isolate(datasets$get_data("d2", filtered = TRUE))
  expect_identical(
    vapply(unfiltered, class, ""),
    vapply(filtered, class, "")
  )
})
