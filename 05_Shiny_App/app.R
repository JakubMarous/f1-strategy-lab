library(shiny)
folder <- if (file.exists("dashboard.R")) "." else "05_Shiny_App"
source(file.path(folder, "dashboard.R"), local = TRUE)
archive <- dashboard_data(file.path(folder, ".."))
ui <- fluidPage(title = "F1 Strategy Lab",
  HTML(dashboard_markup(folder, archive[setdiff(names(archive), race_tables)])))
server <- function(input, output, session) {
  observeEvent(input$race_key, {
    key <- input$race_key
    req(length(key) == 1L, key %in% archive$races$session_key)
    payload <- lapply(archive[race_tables], function(x) dashboard_tsv(x[x$session_key == key, , drop = FALSE]))
    session$sendCustomMessage("race_detail", list(key = key, tables = payload))
  })
}
shinyApp(ui, server)
