library(shiny)
app <- source("app_top_three.R", local = TRUE)$value
runApp(app, host = "127.0.0.1", port = 3838, launch.browser = FALSE)
