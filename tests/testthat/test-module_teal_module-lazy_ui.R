lazy_test_module <- function(label = "m1", ui = NULL) {
  if (is.null(ui)) {
    ui <- function(id) shiny::tags$p(id = shiny::NS(id, "marker"), "REAL_MODULE_UI")
  }
  module(
    label = label,
    ui = ui,
    server = function(id, data) shiny::moduleServer(id, function(input, output, session) NULL)
  )
}

render_module_ui <- function(mod, active_module_id = mod$path) {
  htmltools::renderTags(.ui_teal_module(id = "x", modules = mod, active_module_id = active_module_id))$html
}

describe("teal.lazy_module_ui = TRUE (default)", {
  it("renders only a placeholder for a non-active module", {
    withr::local_options(teal.lazy_module_ui = TRUE)
    mod <- modules(lazy_test_module())$children[[1]]
    html <- render_module_ui(mod, "another_module")

    expect_no_match(html, "REAL_MODULE_UI", fixed = TRUE)
    expect_match(html, "id=\"x-lazy_ui\"", fixed = TRUE)
  })

  it("renders the real UI and the ready handshake for the active module", {
    withr::local_options(teal.lazy_module_ui = TRUE)
    mod <- modules(lazy_test_module())$children[[1]]
    html <- render_module_ui(mod)

    expect_match(html, "REAL_MODULE_UI", fixed = TRUE)
    expect_match(html, "x-lazy_ui_ready", fixed = TRUE)
  })

  it("falls back to a server-side placeholder when the active module ui function fails", {
    withr::local_options(teal.lazy_module_ui = TRUE)
    mod <- modules(lazy_test_module(ui = function(id) stop("ui failed")))$children[[1]]

    html <- expect_no_error(render_module_ui(mod))
    expect_match(html, "id=\"x-lazy_ui_inner\"", fixed = TRUE)
    expect_no_match(html, "lazy_ui_ready", fixed = TRUE)
  })
})

describe("teal.lazy_module_ui = FALSE", {
  it("renders the real UI of a non-active module without the ready handshake", {
    withr::local_options(teal.lazy_module_ui = FALSE)
    mod <- modules(lazy_test_module())$children[[1]]
    html <- render_module_ui(mod, "another_module")

    expect_match(html, "REAL_MODULE_UI", fixed = TRUE)
    expect_no_match(html, "lazy_ui", fixed = TRUE)
  })

  it("falls back to a server-side placeholder when the module ui function fails", {
    withr::local_options(teal.lazy_module_ui = FALSE)
    mod <- modules(lazy_test_module(ui = function(id) stop("ui failed")))$children[[1]]

    html <- expect_no_error(render_module_ui(mod))
    expect_match(html, "id=\"x-lazy_ui_inner\"", fixed = TRUE)
    expect_no_match(html, "lazy_ui_ready", fixed = TRUE)
  })
})

describe("module filter manager with lazy module UI", {
  lazy_fm_filter <- function() {
    teal_slices(teal.slice::teal_slice("iris", "Species"), module_specific = TRUE)
  }
  lazy_fm_args <- function() {
    list(
      id = "test",
      data = teal.data::teal_data(iris = iris, mtcars = mtcars),
      modules = modules(example_module(label = "module_1"), example_module(label = "module_2")),
      filter = lazy_fm_filter()
    )
  }

  it("starts the module filter manager only when the module is opened", {
    withr::local_options(teal.lazy_module_ui = TRUE)
    shiny::testServer(srv_teal, args = lazy_fm_args(), expr = {
      session$setInputs(`teal_modules-active_module_id` = "module_1")
      testthat::expect_true(is.function(slices_global$module_slices_api[["module_1"]]$get_filter_state))
      testthat::expect_null(slices_global$module_slices_api[["module_2"]]$get_filter_state)

      session$setInputs(`teal_modules-active_module_id` = "module_2")
      testthat::expect_true(is.function(slices_global$module_slices_api[["module_2"]]$get_filter_state))
      testthat::expect_identical(
        slices_global$all_slices()[[1]],
        slices_global$module_slices_api[["module_2"]]$get_filter_state()[[1]]
      )
    })
  })

  it("starts the module filter manager for every module at start-up when lazy UI is off", {
    withr::local_options(teal.lazy_module_ui = FALSE)
    shiny::testServer(srv_teal, args = lazy_fm_args(), expr = {
      session$setInputs(`teal_modules-active_module_id` = "module_1")
      testthat::expect_true(is.function(slices_global$module_slices_api[["module_2"]]$get_filter_state))
    })
  })
})
