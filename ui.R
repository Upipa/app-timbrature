library(shiny)

ui <- function(req) {
  opts <- parseQueryString(req$QUERY_STRING)
  if (is.null(opts$code)) {
    build_auth_redirect()
  } else {
    page_navbar(
      title = "Timbrature 2.0",
      sidebar = sidebar(
        title = "Filtri globali",
        conditionalPanel(
          "output.ruolo == 'admin'",
          uiOutput("dipendente_selector")
        ),
        numericInput("anno", "Anno", year(today("Europe/Rome")), step = 1),
        selectInput(
          "mese",
          "Mese",
          mese_choices,
          selected = month(today("Europe/Rome"), label = TRUE)
        ),
        value_box(
          "Banca ore",
          textOutput("banca_ore"),
          showcase = bs_icon("hourglass-split")
        )
      ),
      nav_spacer(),
      turniPanelUI("turni_panel"),
      trasfertePanelUI("trasferte_panel")
    )
  }
}
