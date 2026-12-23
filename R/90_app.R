# Gesamte App: Seitenaufbau und Server --------------------------------------------

PARAMS <- lade_parameter()

app_ui <- function(request) {
  page_navbar(
    title = tr("app.titel"),
    id = "nav",
    lang = SPRACHE,
    bg = "#1f4e79",
    theme = bs_theme(version = 5, primary = "#2b6cb0",
                     base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif")),
    header = tags$head(
      tags$link(rel = "stylesheet", href = "lbt.css"),
      # Enter im Passwortfeld = Anmelden
      tags$script(HTML("$(document).on('keyup', '#zugang-pw', function(e) {
        if (e.key === 'Enter') Shiny.setInputValue('zugang-enter', Date.now()); });"))
    ),
    nav_panel(tr("nav.aktuell"), gaeste_aktuell_ui("gast")),
    nav_panel(tr("nav.verlauf"), gaeste_verlauf_ui("gast", PARAMS)),
    nav_panel(tr("nav.regen_pegel"), gaeste_regen_ui("gast")),
    nav_panel(tr("nav.karte"), gaeste_karte_ui("gast")),
    nav_spacer(),
    nav_panel(tr("nav.forschung"), uiOutput("forschung")),
    footer = div(class = "lbt-fuss", textOutput("datenstand", inline = TRUE))
  )
}

app_server <- function(input, output, session) {
  gaeste_server("gast", PARAMS)

  zugang <- zugang_server("zugang")
  output$forschung <- renderUI({
    z <- zugang()
    if (is.null(z)) zugang_ui("zugang") else forschung_ui("forschung", PARAMS, z)
  })
  observeEvent(zugang(), forschung_server("forschung", PARAMS, zugang, abmelden = function() zugang(NULL)),
               once = TRUE, ignoreNULL = TRUE)

  output$datenstand <- renderText({
    ds <- lade_datenstand()
    if (is.null(ds)) return("")
    paste0(tr("allg.datenstand"), ": ", zeit_text(max(ds$letzter_wert)))
  })
}
