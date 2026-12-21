# The count labels of a filter card are rendered by empty `trigger_visible` outputs, which shiny
# suspends while the card is collapsed. That works only if shiny notices that they were hidden.
local_visibility_app_driver <- function(envir = parent.frame()) {
  testthat::skip_if_not_installed("shinytest2")
  skip_if_too_deep(5)

  data <- iris
  data$Sepal.Length[1:5] <- NA
  data$Petal.Length[1:5] <- NA
  datasets <- init_filtered_data(list(data = data))
  set_filter_state(
    datasets,
    teal_slices(
      teal_slice(dataname = "data", varname = "Sepal.Length"),
      teal_slice(dataname = "data", varname = "Petal.Length"),
      count_type = "all"
    )
  )
  app_driver <- shinytest2::AppDriver$new(
    shinyApp(
      fluidPage(datasets$ui_filter_panel("filter_panel")),
      function(input, output, session) datasets$srv_filter_panel("filter_panel")
    ),
    name = "card_visibility",
    timeout = default_idle_timeout,
    load_timeout = default_idle_timeout * 2,
    wait = TRUE
  )
  withr::defer(app_driver$stop(), envir = envir)
  app_driver$wait_for_idle()
  app_driver
}

# hidden state of the keep-NA count output of the card of `varname`, as last sent to the server
keep_na_hidden <- function(app_driver, varname) {
  app_driver$get_js(sprintf(
    "Object.entries(Shiny.shinyapp.$inputValues).filter(([k, v]) =>
      k.includes('%s') && k.endsWith('keep_na-trigger_visible_hidden')).map(([k, v]) => v)[0]",
    varname
  ))
}

open_card <- function(app_driver, varname) {
  app_driver$run_js(sprintf(
    "[...document.querySelectorAll('.teal-slice.filter-card')].find(c => c.id.includes('%s'))
      .querySelector('.filter-card-header').click();",
    varname
  ))
  Sys.sleep(1) # collapse animation and the 100 ms delay of shiny's size observers
  app_driver$wait_for_idle()
}

testthat::describe("filter card count labels", {
  it("are reported hidden when their card collapses and visible when it expands", {
    app_driver <- local_visibility_app_driver()
    testthat::expect_true(keep_na_hidden(app_driver, "Sepal"))
    open_card(app_driver, "Sepal")
    testthat::expect_false(keep_na_hidden(app_driver, "Sepal"))
    open_card(app_driver, "Petal") # cards of one dataset are an accordion: this collapses Sepal
    testthat::expect_true(keep_na_hidden(app_driver, "Sepal"))
    testthat::expect_false(keep_na_hidden(app_driver, "Petal"))
  })
})

# text of the keep-NA count label of the card of `varname`
keep_na_label <- function(app_driver, varname) {
  app_driver$get_js(sprintf(
    "[...document.querySelectorAll('.teal-slice.filter-card')].find(c => c.id.includes('%s'))
      .querySelector('[id$=\"keep_na-count_label\"]').textContent.trim()",
    varname
  ))
}

testthat::describe("a collapsed filter card", {
  it("shows the counts updated by other filters when it is expanded again", {
    app_driver <- local_visibility_app_driver()
    open_card(app_driver, "Sepal")
    testthat::expect_match(keep_na_label(app_driver, "Sepal"), "(5/5)", fixed = TRUE)
    open_card(app_driver, "Petal") # collapses Sepal
    testthat::expect_true(keep_na_hidden(app_driver, "Sepal"))
    # keep only the rows with a known Petal.Length: the 5 rows with NA Sepal.Length are among those removed
    app_driver$run_js(
      "[...document.querySelectorAll('.teal-slice.filter-card')].find(c => c.id.includes('Petal'))
        .querySelector('[id$=\"keep_na-value\"]').click();"
    )
    app_driver$wait_for_idle()
    open_card(app_driver, "Sepal")
    testthat::expect_match(keep_na_label(app_driver, "Sepal"), "(0/5)", fixed = TRUE)
  })
})
