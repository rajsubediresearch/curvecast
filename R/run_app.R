# Opens the app. Everything in it also works from R, see ?curvecast

run_app <- function(...) shiny::runApp(system.file("app", package = "curvecast"), ...)
