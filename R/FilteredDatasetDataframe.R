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
        private$parent <- parent

        # Keys are matched once per change of the parent and shared by all filter.
        private$join_mask <- reactive(private$get_join_mask(parent()))
      }

      private$data_filtered_fun <- function(sid = "") {
        checkmate::assert_character(sid)
        if (length(sid)) {
          logger::log_debug("filtering data dataname: { dataname }, sid: { sid }")
        } else {
          logger::log_debug("filtering data dataname: { dataname }")
        }
        # No parent: the join keeps all rows.
        join_mask <- if (is.null(private$join_mask)) TRUE else private$join_mask()
        filter_mask <- if (!is.null(join_mask)) private$get_filter_mask(super$get_call(sid), prune = identical(sid, ""))
        if (is.null(filter_mask)) {
          # Masks not available: evaluate the code as returned by `get_call`.
          env <- new.env(parent = parent.env(globalenv()))
          env[[dataname]] <- private$dataset
          if (!is.null(private$parent)) env[[private$parent_name]] <- private$parent()
          eval_expr_with_msg(self$get_call(sid), env)
          return(get(x = dataname, envir = env))
        }
        if (isTRUE(filter_mask) && isTRUE(join_mask)) {
          return(private$dataset)
        }
        keep <- filter_mask & join_mask
        # `dplyr::filter` and `dplyr::semi_join` reset row names unless they are automatic.
        if (all(keep) && .row_names_info(private$dataset) < 0L) {
          return(private$dataset)
        }
        # Same slicing as `dplyr::filter` and `dplyr::semi_join`, done once with integer positions.
        out <- private$dataset[which(keep), , drop = FALSE]
        rownames(out) <- NULL
        out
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
      # Unfiltered data never changes, so its counts are computed only once (on the first call)
      if (is.null(private$unfiltered_overview)) {
        private$unfiltered_overview <- list(
          obs = nrow(private$dataset),
          subjects = if (length(subject_keys) > 0) .count_subjects(private$dataset, subject_keys)
        )
      }
      data_filtered <- self$get_dataset(TRUE)
      if (length(subject_keys) == 0) {
        data.frame(
          dataname = private$dataname,
          obs = private$unfiltered_overview$obs,
          obs_filtered = nrow(data_filtered())
        )
      } else {
        data.frame(
          dataname = private$dataname,
          obs = private$unfiltered_overview$obs,
          obs_filtered = nrow(data_filtered()),
          subjects = private$unfiltered_overview$subjects,
          subjects_filtered = .count_subjects(data_filtered(), subject_keys)
        )
      }
    }
  ),

  # private fields ----
  private = list(
    parent_name = character(0),
    join_keys = character(0),
    parent = NULL, # reactive
    join_mask = NULL, # reactive
    filter_masks = list(), # rows kept by each filter condition

    # Arguments of the join with the parent: columns of the parent (`y_cols`) and `by` (`NULL` for a natural join).
    get_join_args = function() {
      parent_keys <- unname(private$join_keys)
      dataset_keys <- names(private$join_keys)
      by <- if (length(parent_keys) == 0 || length(dataset_keys) == 0) {
        NULL
      } else if (identical(parent_keys, dataset_keys)) {
        parent_keys
      } else {
        stats::setNames(parent_keys, dataset_keys)
      }
      list(y_cols = parent_keys, by = by)
    },

    # Gets the `<-` call joining this dataset with its parent, `NULL` without parent.
    get_merge_call = function() {
      dataname <- private$dataname
      parent_dataname <- private$parent_name
      if (identical(parent_dataname, character(0))) {
        return(NULL)
      }
      args <- private$get_join_args()

      y_arg <- if (length(args$y_cols) == 0L) {
        parent_dataname
      } else {
        sprintf(
          "%s[, c(%s), drop = FALSE]",
          parent_dataname,
          toString(dQuote(args$y_cols, q = FALSE))
        )
      }

      call(
        "<-",
        as.name(dataname),
        as.call(
          c(
            str2lang("dplyr::semi_join"),
            x = as.name(dataname),
            y = str2lang(y_arg),
            if (is.null(args$by)) list() else list(by = args$by)
          )
        )
      )
    },

    # Rows kept by the join with `parent_data`: `TRUE` (all rows), a logical vector, or `NULL` if not computable.
    get_join_mask = function(parent_data) {
      dataset <- private$dataset
      logger::log_debug("matching keys of dataname: { private$dataname } with parent: { private$parent_name }")
      tryCatch(
        {
          args <- private$get_join_args()
          key_cols <- names(private$join_keys)
          if (length(key_cols) == 0L) {
            key_cols <- intersect(args$y_cols, colnames(dataset))
          }
          # Same join as `get_merge_call`, on the key columns and a row index only.
          keys <- dataset[key_cols]
          keys[[".teal_slice_row_id"]] <- seq_len(nrow(dataset))
          y <- if (length(args$y_cols)) parent_data[, args$y_cols, drop = FALSE] else parent_data
          joined <- if (is.null(args$by)) dplyr::semi_join(keys, y) else dplyr::semi_join(keys, y, by = args$by)
          mask <- logical(nrow(dataset))
          mask[joined[[".teal_slice_row_id"]]] <- TRUE
          if (all(mask) && .row_names_info(dataset) < 0L) TRUE else mask
        },
        error = function(e) NULL
      )
    },

    # Rows kept by `filter_call`: `TRUE` (no filter), a logical vector, or `NULL` if not computable.
    get_filter_mask = function(filter_call, prune = FALSE) {
      if (is.null(filter_call)) {
        return(TRUE)
      }
      rhs <- filter_call[[1L]][[3L]]
      if (length(filter_call) != 1L || !identical(rhs[[1L]], quote(dplyr::filter))) {
        return(NULL)
      }
      # `dplyr::filter` keeps rows where all conditions are `TRUE`: each condition is cached on its own.
      conditions <- unlist(lapply(as.list(rhs)[-(1:2)], split_and_conditions))
      names(conditions) <- vapply(conditions, deparse1, character(1L))
      new_conditions <- conditions[!names(conditions) %in% names(private$filter_masks)]
      if (length(new_conditions)) {
        masks <- private$eval_conditions(new_conditions)
        if (is.null(masks)) {
          return(NULL)
        }
        private$filter_masks[names(new_conditions)] <- masks
      }
      masks <- private$filter_masks[names(conditions)]
      if (prune) private$filter_masks <- masks
      Reduce(`&`, masks)
    },

    # Evaluates conditions as `dplyr::filter` does, without copying rows; `NULL` if one is not a logical vector.
    eval_conditions = function(conditions) {
      env <- new.env(parent = parent.env(globalenv()))
      quosures <- stats::setNames(
        lapply(conditions, rlang::new_quosure, env = env),
        sprintf(".teal_slice_condition_%d", seq_along(conditions))
      )
      tryCatch(
        {
          values <- dplyr::mutate(private$dataset, !!!quosures, .keep = "none")
          masks <- lapply(names(quosures), function(x) values[[x]])
          if (!all(vapply(masks, is.logical, logical(1L)))) {
            return(NULL)
          }
          lapply(masks, function(x) x & !is.na(x))
        },
        error = function(e) NULL
      )
    }
  )
)

# Splits a condition on its top-level `&` into a list of conditions.
split_and_conditions <- function(x) {
  if (is.call(x) && identical(x[[1L]], as.name("&"))) {
    c(split_and_conditions(x[[2L]]), split_and_conditions(x[[3L]]))
  } else {
    list(x)
  }
}

#' Count unique subjects
#'
#' @param data (`data.frame`) A data.frame with `keys` as column, usually analysis dataset.
#' @param keys (`character`) names of the columns that identify a subject.
#' @return `integer(1)` number of unique combinations of `keys` in `data`.
#' @keywords internal
#' @noRd
.count_subjects <- function(data, keys) {
  nrow(unique(data[keys]))
}
