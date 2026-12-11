local_debounce_app_driver <- function(envir = parent.frame()) {
  testthat::skip_if_not_installed("shinytest2")
  skip_if_too_deep(5)

  datasets <- init_filtered_data(list(iris = iris))
  set_filter_state(datasets, teal_slices(teal_slice(dataname = "iris", varname = "Species")))

  ui <- fluidPage(datasets$ui_filter_panel("filter_panel"))
  server <- function(input, output, session) {
    datasets$srv_filter_panel("filter_panel")
    n_updates <- reactiveVal(0L)
    observe({
      datasets$get_data("iris", filtered = TRUE)
      isolate(n_updates(n_updates() + 1L))
    })
    exportTestValues(
      n_updates = n_updates(),
      selected = get_filter_state(datasets)[[1]]$selected,
      n_rows = nrow(datasets$get_data("iris", filtered = TRUE))
    )
  }

  app_driver <- shinytest2::AppDriver$new(
    shinyApp(ui, server),
    name = "filter_debounce",
    timeout = default_idle_timeout,
    load_timeout = default_idle_timeout * 2,
    wait = TRUE
  )
  withr::defer(app_driver$stop(), envir = envir)
  app_driver$wait_for_idle()
  app_driver
}

# Clicks the checkboxes of the Species filter `interval` ms apart.
click_species <- function(app_driver, values, interval) {
  app_driver$run_js(
    sprintf(
      "const values = %s;
      values.forEach((v, i) => setTimeout(() => document.querySelector(
        `#filter_panel-active-iris-filter-iris_Species-inputs-selection input[value='${v}']`
      ).click(), %d * i));",
      jsonlite::toJSON(values), interval
    )
  )
  Sys.sleep(interval / 1000 * length(values))
  app_driver$wait_for_idle(duration = 1500)
}

testthat::describe("filter card selection delay", {
  it("applies checkbox clicks less than 200 ms apart once, with the final selection", {
    app_driver <- local_debounce_app_driver()
    n_init <- app_driver$get_value(export = "n_updates")
    click_species(app_driver, c("setosa", "versicolor", "virginica", "setosa"), interval = 50)
    testthat::expect_identical(app_driver$get_value(export = "n_updates") - n_init, 1L)
    testthat::expect_identical(app_driver$get_value(export = "selected"), "setosa")
    testthat::expect_identical(app_driver$get_value(export = "n_rows"), 50L)
  })

  it("applies every checkbox click when the clicks are more than 200 ms apart", {
    app_driver <- local_debounce_app_driver()
    n_init <- app_driver$get_value(export = "n_updates")
    click_species(app_driver, c("setosa", "versicolor", "virginica", "setosa"), interval = 600)
    testthat::expect_identical(app_driver$get_value(export = "n_updates") - n_init, 4L)
    testthat::expect_identical(app_driver$get_value(export = "selected"), "setosa")
    testthat::expect_identical(app_driver$get_value(export = "n_rows"), 50L)
  })
})
