# DataframeFilteredDataset ------

#' @name DataframeFilteredDataset
#' @docType class
#' @title The `DataframeFilteredDataset` `R6` class
#'
#' @examples
#' # use non-exported function from teal.slice
#' DataframeFilteredDataset <- getFromNamespace("DataframeFilteredDataset", "teal.slice")
#'
#' library(shiny)
#'
#' ds <- DataframeFilteredDataset$new(iris, "iris")
#' ds$set_filter_state(
#'   teal_slices(
#'     teal_slice(dataname = "iris", varname = "Species", selected = "virginica"),
#'     teal_slice(dataname = "iris", varname = "Petal.Length", selected = c(2.0, 5))
#'   )
#' )
#' isolate(ds$get_filter_state())
#' isolate(ds$get_call())
#'
#' ## set_filter_state
#' dataset <- DataframeFilteredDataset$new(iris, "iris")
#' fs <- teal_slices(
#'   teal_slice(dataname = "iris", varname = "Species", selected = "virginica"),
#'   teal_slice(dataname = "iris", varname = "Petal.Length", selected = c(2.0, 5))
#' )
#' dataset$set_filter_state(state = fs)
#' isolate(dataset$get_filter_state())
#'
#' @keywords internal
#'
DataframeFilteredDataset <- R6::R6Class( # nolint
  classname = "DataframeFilteredDataset",
  inherit = FilteredDataset,

  # public fields ----
  public = list(
    #' @description
    #' Initializes this `DataframeFilteredDataset` object.
    #'
    #' @param dataset (`data.frame`)
    #'  single `data.frame` for which filters are rendered.
    #' @param dataname (`character(1)`)
    #'  syntactically valid name given to the dataset.
    #' @param keys (`character`) optional
    #'  vector of primary key column names.
    #' @param parent_name (`character(1)`)
    #'   name of the parent dataset.
    #' @param parent (`reactive`)
    #'   that returns a filtered `data.frame` from other `FilteredDataset` named `parent_name`.
    #'   Passing `parent` results in a `reactive` link that causes re-filtering of this `dataset`
    #'   based on the changes in `parent`.
    #' @param join_keys (`character`)
    #'   vector of names of columns in this dataset to join with `parent` dataset.
    #'   If column names in the parent do not match these, they should be given as the names of this vector.
    #' @param label (`character(1)`)
    #'   label to describe the dataset.
    #'
    #' @return Object of class `DataframeFilteredDataset`, invisibly.
    #'
    initialize = function(dataset,
                          dataname,
                          keys = character(0),
                          parent_name = character(0),
                          parent = NULL,
                          join_keys = character(0),
                          label = character(0)) {
      checkmate::assert_data_frame(dataset)
      super$initialize(dataset, dataname, keys, label)

      # overwrite filtered_data if there is relationship with parent dataset
      if (!is.null(parent)) {
        checkmate::assert_character(parent_name, len = 1)
        checkmate::assert_character(join_keys, min.len = 1)

        private$parent_name <- parent_name
        private$join_keys <- join_keys

        # Keys are matched once per change of the parent and shared by all filter.
        private$join_mask <- reactive(private$get_join_mask(parent()))

        private$data_filtered_fun <- function(sid = "") {
          checkmate::assert_character(sid)
          if (length(sid)) {
            logger::log_debug("filtering data dataname: { dataname }, sid: { sid }")
          } else {
            logger::log_debug("filtering data dataname: { dataname }")
          }
          env <- new.env(parent = parent.env(globalenv()))
          env[[dataname]] <- private$dataset

          # Check if the dataset is unchanged: no filter in the ancestors
          join_mask <- private$join_mask()
          if (is.null(join_mask)) {
            # The keys could not be matched: evaluate the code as returned by `get_call`.
            env[[parent_name]] <- parent()
            filter_call <- self$get_call(sid)
          } else {
            filter_call <- super$get_call(sid)
            if (!isTRUE(join_mask)) {
              if (is.null(filter_call)) {
                # `dplyr::semi_join` returns `dplyr_row_slice(x, <positions of the matched rows>)`.
                # Integer positions slice faster than a logical mask.
                env[[dataname]] <- dplyr::dplyr_row_slice(private$dataset, which(join_mask))
              } else {
                # The rows kept by the join are added as one more condition of the filter call.
                env[[".teal_slice_join_mask"]] <- join_mask
                filter_call <- private$add_join_mask(filter_call)
              }
            }
          }
          eval_expr_with_msg(filter_call, env)
          get(x = dataname, envir = env)
        }
      }

      private$add_filter_states(
        filter_states = init_filter_states(
          data = dataset,
          data_reactive = private$data_filtered_fun,
          dataname = dataname,
          keys = self$get_keys()
        ),
        id = "filter"
      )

      # todo: Should we make these defaults? It could be handled by the app developer
      if (!is.null(parent)) {
        logger::log_debug("Excluding { parent_name } columns from possible teal_slices for dataname: { dataname }")
        fs <- teal_slices(
          exclude_varnames = structure(
            list(intersect(colnames(dataset), colnames(isolate(parent())))),
            names = private$dataname
          )
        )
        self$set_filter_state(fs)
      }

      invisible(self)
    },

    #' @description
    #' Gets the subset expression.
    #'
    #' This function returns subset expressions equivalent to selected items
    #' within each of `filter_states`. Configuration of the expressions is constant and
    #' depends on `filter_states` type and order which are set during initialization.
    #' This class contains single `FilterStates` which contains single `state_list`
    #' and all `FilterState` objects apply to one argument (`...`) in a `dplyr::filter` call.
    #'
    #' @param sid (`character`)
    #'  when specified, the method returns code containing conditions calls of
    #'  `FilterState` objects with `sid` different to that of this `sid` argument.
    #'
    #' @return Either a `list` of length 1 containing a filter `call`, or `NULL`.
    get_call = function(sid = "") {
      filter_call <- super$get_call(sid)
      merge_call <- private$get_merge_call()
      c(filter_call, merge_call)
    },

    #' @description
    #' Set filter state.
    #'
    #' @param state (`teal_slices`)
    #' @return `NULL`, invisibly.
    #'
    set_filter_state = function(state) {
      isolate({
        logger::log_debug("FilteredDatasetDataframe$set_filter_state initializing, dataname: { private$dataname }")
        checkmate::assert_class(state, "teal_slices")
        state_datanames <- unique(vapply(state, `[[`, character(1L), "dataname"))
        checkmate::assert_subset(state_datanames, private$dataname)
        super$set_filter_state(state = state)
        private$get_filter_states()[[1L]]$set_filter_state(state = state)
        invisible(NULL)
      })
    },

    #' @description
    #' Remove one or more `FilterState` form a `FilteredDataset`.
    #'
    #' @param state (`teal_slices`)
    #'   specifying `FilterState` objects to remove;
    #'   `teal_slice`s may contain only `dataname` and `varname`, other elements are ignored
    #'
    #' @return `NULL`, invisibly.
    #'
    remove_filter_state = function(state) {
      checkmate::assert_class(state, "teal_slices")

      isolate({
        logger::log_debug(
          "FilteredDatasetDataframe$remove_filter_state removing filter(s), dataname: { private$dataname }"
        )

        varnames <- unique(unlist(lapply(state, "[[", "varname")))
        private$get_filter_states()[[1]]$remove_filter_state(state)
      })

      invisible(NULL)
    },

    #' @description
    #' UI module to add filter variable for this dataset.
    #'
    #' @param id (`character(1)`)
    #'   `shiny` module instance id.
    #'
    #' @return `shiny.tag`
    ui_add = function(id) {
      ns <- NS(id)
      tagList(
        tags$div(
          tags$label("Add", tags$code(self$get_dataname()), "filter")
        ),
        private$get_filter_states()[["filter"]]$ui_add(id = ns("filter"))
      )
    },

    #' @description
    #' Creates row for filter overview in the form of \cr
    #' `dataname -- observations (remaining/total)` - data.frame
    #' @return A `data.frame`.
    get_filter_overview = function() {
      logger::log_debug("FilteredDataset$srv_filter_overview initializing for dataname: { private$dataname }")
      # Gets filter overview subjects number and returns a list
      # of the number of subjects of filtered/non-filtered datasets
      subject_keys <- if (length(private$parent_name) > 0) {
        names(private$join_keys)
      } else {
        self$get_keys()
      }
      dataset <- self$get_dataset()
      data_filtered <- self$get_dataset(TRUE)
      if (length(subject_keys) == 0) {
        data.frame(
          dataname = private$dataname,
          obs = nrow(dataset),
          obs_filtered = nrow(data_filtered())
        )
      } else {
        data.frame(
          dataname = private$dataname,
          obs = nrow(dataset),
          obs_filtered = nrow(data_filtered()),
          subjects = nrow(unique(dataset[subject_keys])),
          subjects_filtered = nrow(unique(data_filtered()[subject_keys]))
        )
      }
    }
  ),

  # private fields ----
  private = list(
    parent_name = character(0),
    join_keys = character(0),
    join_mask = NULL, # reactive

    # @description
    # Gets the call joining this dataset with its parent.
    # @return A `<-` call or `NULL` if the dataset has no parent.
    get_merge_call = function() {
      dataname <- private$dataname
      parent_dataname <- private$parent_name
      if (identical(parent_dataname, character(0))) {
        return(NULL)
      }

      join_keys <- private$join_keys
      parent_keys <- unname(join_keys)
      dataset_keys <- names(join_keys)

      y_arg <- if (length(parent_keys) == 0L) {
        parent_dataname
      } else {
        sprintf(
          "%s[, c(%s), drop = FALSE]",
          parent_dataname,
          toString(dQuote(parent_keys, q = FALSE))
        )
      }

      more_args <- if (length(parent_keys) == 0 || length(dataset_keys) == 0) {
        list()
      } else if (identical(parent_keys, dataset_keys)) {
        list(by = parent_keys)
      } else {
        list(by = stats::setNames(parent_keys, dataset_keys))
      }

      call(
        "<-",
        as.name(dataname),
        as.call(
          c(
            str2lang("dplyr::semi_join"),
            x = as.name(dataname),
            y = str2lang(y_arg),
            more_args
          )
        )
      )
    },

    # @description
    # Gets the rows of this dataset kept by the join with the parent.
    #
    # The join from `get_merge_call` is evaluated on the key columns only (plus a row index),
    # so the matching rules are the same as in the code returned by `get_call`.
    # @param parent_data (`data.frame`) filtered data of the parent.
    # @return
    # - `TRUE` if the join keeps this dataset unchanged,
    # - `logical` vector with one element per row of the dataset otherwise,
    # - `NULL` if the join cannot be replaced by a mask (grouped data or the join fails).
    get_join_mask = function(parent_data) {
      dataset <- private$dataset
      # Conditions of `dplyr::filter` are evaluated by group: a mask of the whole dataset cannot be used.
      if (inherits(dataset, c("grouped_df", "rowwise_df"))) {
        return(NULL)
      }
      logger::log_debug("matching keys of dataname: { private$dataname } with parent: { private$parent_name }")
      tryCatch(
        {
          key_cols <- names(private$join_keys)
          if (length(key_cols) == 0L) {
            key_cols <- intersect(unname(private$join_keys), colnames(dataset))
          }
          row_id <- ".teal_slice_row_id"
          keys <- dataset[key_cols]
          keys[[row_id]] <- seq_len(nrow(dataset))
          env <- new.env(parent = parent.env(globalenv()))
          env[[private$dataname]] <- keys
          env[[private$parent_name]] <- parent_data
          eval(private$get_merge_call(), envir = env)
          # Index assignment is O(n), faster than `%in%` matching.
          mask <- logical(nrow(dataset))
          mask[env[[private$dataname]][[row_id]]] <- TRUE
          # The join also resets row names which are not automatic, the mask keeps the same behavior.
          if (all(mask) && .row_names_info(dataset) < 0L) TRUE else mask
        },
        error = function(e) NULL
      )
    },

    # @description
    # Adds the rows kept by the join (`.teal_slice_join_mask` in the evaluation environment)
    # as a condition of the filter call.
    # `dplyr::filter` evaluates every condition on the whole dataset, so the result is the same
    # as filtering first and joining afterwards, as in the code returned by `get_call`.
    # @param filter_call (`list` of `call`s) as returned by `super$get_call()`.
    # @return `list` of `call`s.
    add_join_mask = function(filter_call) {
      # `dataname <- dplyr::filter(dataname, ...)`: the mask matches the rows of the unfiltered dataset.
      filter_call[[1L]][[3L]] <- as.call(c(as.list(filter_call[[1L]][[3L]]), quote(.env$.teal_slice_join_mask)))
      filter_call
    }
  )
)
