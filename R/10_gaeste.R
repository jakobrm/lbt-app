# Gaestebereich -----------------------------------------------------------------
# Zeigt nur Parameter mit gaeste = TRUE in parameter.csv und nur Werte mit Flag 0
# (die Stunden- und Tageswerte enthalten ohnehin nur gepruefte Werte).

GAESTE_STATIONEN <- c("EIBELSFL01", "LAINBACH01")
FARBEN <- c(blau = "#2b6cb0", gruen = "#2f855a", orange = "#c05621", grau = "#718096", rot = "#c53030")

# Stundenwerte der letzten n Tage (Jahreswechsel beruecksichtigt)
stunden_letzte_tage <- function(tage = 7) {
  jetzt <- Sys.time()
  jahre <- unique(format(c(jetzt - tage * 86400, jetzt), "%Y", tz = "UTC"))
  x <- lade_aggregiert("stunde", GAESTE_STATIONEN, jahre)
  if (is.null(x) || nrow(x) == 0) return(NULL)
  # Bezugspunkt ist der juengste vorhandene Wert, damit die Anzeige auch bei Uebertragungspausen etwas zeigt
  ende <- max(x$datetime)
  x[datetime > ende - tage * 86400]
}

kachel <- function(titel, wert, einheit, zusatz = NULL, farbe = FARBEN[["blau"]]) {
  div(class = "lbt-kachel", style = paste0("border-top: 4px solid ", farbe),
      div(class = "lbt-kachel-titel", titel),
      div(class = "lbt-kachel-wert", wert, span(class = "lbt-kachel-einheit", einheit)),
      if (!is.null(zusatz)) div(class = "lbt-kachel-zusatz", zusatz))
}

zahl <- function(x, stellen = 1) {
  if (length(x) == 0 || is.na(x)) return("\u2013")
  formatC(x, format = "f", digits = stellen, decimal.mark = if (SPRACHE == "de") "," else ".")
}

# dygraph fuer eine oder zwei Reihen (zweite Reihe auf rechter Achse)
lbt_dygraph <- function(x, gruppe = NULL, haupttitel = NULL, balken = FALSE, ylab = NULL, y2lab = NULL,
                        farben = unname(FARBEN[c("blau", "orange")]), hoehe = NULL, rechter_rand = 5) {
  d <- dygraph(x, main = haupttitel, group = gruppe, height = hoehe)
  d <- dyOptions(d, colors = farben[seq_len(ncol(x))], drawGrid = TRUE, gridLineColor = "#e2e8f0",
                 connectSeparatedPoints = FALSE, labelsUTC = TRUE, strokeWidth = 1.6,
                 includeZero = balken, fillGraph = FALSE, rightGap = rechter_rand)
  # Achtung: dyOptions() nur EINMAL aufrufen, ein zweiter Aufruf setzt alle anderen Optionen
  # (z. B. labelsUTC) auf die Standardwerte zurueck.
  if (balken) d <- dyBarChart(d)
  d <- dyAxis(d, "y", label = ylab)
  if (ncol(x) > 1) {
    d <- dySeries(d, names(x)[2], axis = "y2")
    d <- dyAxis(d, "y2", label = y2lab, independentTicks = TRUE, axisLabelWidth = 50)
  }
  d <- dyAxis(d, "y", axisLabelWidth = 50)
  d <- dy_zeitachse(d)
  d <- dyLegend(d, show = "always", labelsSeparateLines = FALSE, width = 400)
  d <- dyCrosshair(d, direction = "vertical")
  dyRangeSelector(d, height = 20, strokeColor = "")
}

# Breite Tabelle (Zeit x Parameter) aus Langformat
breit <- function(x, zeit, ids) {
  x <- x[paste(station, param_id) %in% ids]
  if (nrow(x) == 0) return(NULL)
  x[, spalte := paste(station, param_id)]
  w <- dcast(x, as.formula(paste(zeit, "~ spalte")), value.var = "value")
  fehlend <- setdiff(ids, names(w))
  for (f in fehlend) w[, (f) := NA_real_]
  setcolorder(w, c(zeit, ids))
  w
}

# UI --------------------------------------------------------------------------
gaeste_aktuell_ui <- function(id) {
  ns <- NS(id)
  tagList(
    p(class = "lbt-intro", tr("aktuell.intro")),
    uiOutput(ns("kacheln")),
    h4(tr("aktuell.letzte_7_tage")),
    layout_columns(col_widths = c(6, 6),
      card(card_header(tr("station.EIBELSFL01")), dygraphOutput(ns("g_meteo"), height = "280px")),
      card(card_header(tr("station.LAINBACH01")), dygraphOutput(ns("g_pegel"), height = "280px"))
    )
  )
}

gaeste_verlauf_ui <- function(id, params) {
  ns <- NS(id)
  g <- params[gaeste == TRUE]
  wahl <- setNames(paste(g$station, g$param_id),
                   paste0(param_name(g$station, g$param_id, params), " (", tr(paste0("station.", g$station)), ")"))
  layout_sidebar(
    sidebar = sidebar(
      selectInput(ns("param"), tr("verlauf.parameter"), choices = wahl),
      radioButtons(ns("ansicht"), tr("verlauf.ansicht"),
                   choices = setNames(c("stunde", "tag"), c(tr("verlauf.stuendlich"), tr("verlauf.taeglich")))),
      conditionalPanel(sprintf("input['%s'] == 'tag'", ns("ansicht")),
                       dateRangeInput(ns("zeitraum"), tr("verlauf.zeitraum"), start = Sys.Date() - 365,
                                      end = Sys.Date(), language = SPRACHE, format = "dd.mm.yyyy",
                                      weekstart = 1, separator = "\u2013")),
      p(class = "lbt-hinweis", tr("verlauf.hinweis"))
    ),
    card(full_screen = TRUE, dygraphOutput(ns("grafik"), height = "420px"))
  )
}

gaeste_regen_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h4(tr("regen.titel")),
    p(class = "lbt-intro", tr("regen.intro")),
    dateRangeInput(ns("regen_zeitraum"), tr("verlauf.zeitraum"), start = Sys.Date() - 30, end = Sys.Date(),
                   language = SPRACHE, format = "dd.mm.yyyy", weekstart = 1, separator = "\u2013"),
    card(full_screen = TRUE,
         dygraphOutput(ns("g_regen"), height = "200px"),
         dygraphOutput(ns("g_bach"), height = "300px"))
  )
}

gaeste_karte_ui <- function(id) {
  ns <- NS(id)
  tagList(p(class = "lbt-intro", tr("karte.intro")),
          if (requireNamespace("leaflet", quietly = TRUE)) leaflet::leafletOutput(ns("karte"), height = "520px")
          else tableOutput(ns("tabelle")))
}

# Server ------------------------------------------------------------------------
gaeste_server <- function(id, params) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # Index alle 15 Minuten neu pruefen, damit neue Daten ohne Neustart erscheinen
    takt <- reactiveTimer(INDEX_MAX_MIN * 60 * 1000)
    letzte <- reactive({ takt(); stunden_letzte_tage(7) })

    output$kacheln <- renderUI({
      x <- letzte(); ds <- lade_datenstand()
      if (is.null(x)) return(div(class = "alert alert-warning", tr("aktuell.keine_daten")))
      letzter <- function(st, pa) { z <- x[station == st & param_id == pa & !is.na(value)]; if (nrow(z)) z[which.max(datetime)] else NULL }
      wert_kachel <- function(st, pa, stellen, farbe, trend = FALSE) {
        z <- letzter(st, pa)
        zus <- if (is.null(z)) tr("aktuell.keine_daten") else tr("aktuell.stand", zeit_text(z$datetime))
        if (!is.null(z) && trend) {
          v <- x[station == st & param_id == pa & datetime == z$datetime - 3 * 3600, value]
          if (length(v) == 1 && !is.na(v)) {
            d <- z$value - v
            schwelle <- max(0.5, abs(v) * 0.02)
            zus <- paste0(if (d > schwelle) paste("\u2197", tr("aktuell.trend_steigt"))
                          else if (d < -schwelle) paste("\u2198", tr("aktuell.trend_faellt"))
                          else paste("\u2192", tr("aktuell.trend_gleich")), " \u00b7 ", zus)
          }
        }
        kachel(param_name(st, pa, params), zahl(if (is.null(z)) NA else z$value, stellen),
               param_einheit(st, pa, params), zus, farbe)
      }
      # Niederschlag: Summe der letzten 24 Stunden (nur wenn genug Stunden vorhanden)
      n <- x[station == "EIBELSFL01" & param_id == "1020"]
      n24 <- if (nrow(n)) n[datetime > max(datetime) - 86400] else n
      summe <- if (nrow(n24) >= 22 && !anyNA(n24$value)) sum(n24$value) else NA
      regen <- kachel(tr("aktuell.niederschlag_24h"), zahl(summe), "mm",
                      if (nrow(n24)) tr("aktuell.stand", zeit_text(max(n24$datetime))) else tr("aktuell.keine_daten"),
                      FARBEN[["blau"]])
      layout_column_wrap(width = "200px", fill = FALSE,
        wert_kachel("EIBELSFL01", "11", 1, FARBEN[["orange"]]),
        regen,
        wert_kachel("EIBELSFL01", "107", 1, FARBEN[["grau"]]),
        wert_kachel("LAINBACH01", "0001", 1, FARBEN[["blau"]], trend = TRUE),
        wert_kachel("LAINBACH01", "0006", 0, FARBEN[["gruen"]]),
        wert_kachel("LAINBACH01", "0002", 1, FARBEN[["blau"]])
      )
    })

    zwei_reihen <- function(x, st, ids, balken_erste = FALSE) {
      w <- breit(x, "datetime", paste(st, ids))
      if (is.null(w)) return(NULL)
      setnames(w, -1, paste0(param_name(rep(st, length(ids)), ids, params), " (",
                             param_einheit(rep(st, length(ids)), ids, params), ")"))
      als_xts(w$datetime, as.matrix(w[, -1]))
    }
    output$g_meteo <- renderDygraph({
      z <- zwei_reihen(letzte(), "EIBELSFL01", c("11", "1020")); req(z)
      d <- lbt_dygraph(z, farben = unname(FARBEN[c("orange", "blau")]), ylab = names(z)[1], y2lab = names(z)[2])
      dySeries(d, names(z)[2], axis = "y2", stepPlot = TRUE, fillGraph = TRUE)
    })
    output$g_pegel <- renderDygraph({
      z <- zwei_reihen(letzte(), "LAINBACH01", c("0001", "0006")); req(z)
      lbt_dygraph(z, farben = unname(FARBEN[c("blau", "gruen")]), ylab = names(z)[1], y2lab = names(z)[2])
    })

    # Verlauf
    output$grafik <- renderDygraph({
      req(input$param)
      sp <- strsplit(input$param, " ")[[1]]; st <- sp[1]; pa <- sp[2]
      titel <- paste0(param_name(st, pa, params), " (", param_einheit(st, pa, params), ")")
      if (input$ansicht == "stunde") {
        x <- letzte()[station == st & param_id == pa]
        validate(need(nrow(x) > 0, tr("allg.keine_daten")))
        z <- als_xts(x$datetime, matrix(x$value, dimnames = list(NULL, titel)))
      } else {
        req(input$zeitraum)
        von <- input$zeitraum[1]; bis <- input$zeitraum[2]
        x <- lade_aggregiert("tag", st, seq(as.integer(format(von, "%Y")), as.integer(format(bis, "%Y"))))
        validate(need(!is.null(x), tr("allg.keine_daten")))
        x <- x[param_id == pa & datum >= von & datum <= bis]
        validate(need(nrow(x) > 0, tr("allg.keine_daten")))
        # Luecken sichtbar machen: fehlende Tage als NA einsetzen
        alle <- data.table(datum = seq(min(x$datum), max(x$datum), by = "day"))
        x <- x[alle, on = "datum"]
        z <- als_xts(x$datum, matrix(x$value, dimnames = list(NULL, titel)))
      }
      agg <- params$aggregation[params$station == st & params$param_id == pa]
      lbt_dygraph(z, balken = identical(agg, "sum"), ylab = titel)
    })

    # Regen und Bach: zwei verbundene Grafiken (gleiche Gruppe = gemeinsamer Zoom)
    regen_daten <- reactive({
      req(input$regen_zeitraum)
      von <- input$regen_zeitraum[1]; bis <- input$regen_zeitraum[2]
      x <- lade_aggregiert("stunde", GAESTE_STATIONEN, seq(as.integer(format(von, "%Y")), as.integer(format(bis, "%Y"))))
      validate(need(!is.null(x), tr("allg.keine_daten")))
      x[datetime >= tag_beginn(von) & datetime < tag_beginn(bis + 1)]
    })
    # gemeinsames Stundenraster, damit beide Grafiken exakt die gleiche Zeitachse haben
    raster <- reactive({
      x <- regen_daten()
      validate(need(nrow(x) > 0, tr("allg.keine_daten")))
      data.table(datetime = seq(min(x$datetime), max(x$datetime), by = "hour"))
    })
    output$g_regen <- renderDygraph({
      x <- breit(regen_daten(), "datetime", "EIBELSFL01 1020")
      validate(need(!is.null(x), tr("allg.keine_daten")))
      x <- x[raster(), on = "datetime"]
      z <- als_xts(x$datetime, matrix(x[[2]], dimnames = list(NULL, tr("regen.niederschlag"))))
      # rechts gleich viel Platz wie die zweite Achse der unteren Grafik, damit die Zeitachsen buendig sind
      d <- lbt_dygraph(z, gruppe = "regen_bach", balken = TRUE, ylab = "mm/h", farben = FARBEN[["blau"]],
                       rechter_rand = 62)
      dyRangeSelector(d, height = 1, strokeColor = "")
    })
    output$g_bach <- renderDygraph({
      x <- breit(regen_daten(), "datetime", c("LAINBACH01 0001", "LAINBACH01 0006"))
      validate(need(!is.null(x), tr("allg.keine_daten")))
      x <- x[raster(), on = "datetime"]
      setnames(x, -1, paste0(param_name(c("LAINBACH01", "LAINBACH01"), c("0001", "0006"), params), " (",
                             param_einheit(c("LAINBACH01", "LAINBACH01"), c("0001", "0006"), params), ")"))
      z <- als_xts(x$datetime, as.matrix(x[, -1]))
      lbt_dygraph(z, gruppe = "regen_bach", ylab = names(x)[2], y2lab = names(x)[3],
                  farben = unname(FARBEN[c("blau", "gruen")]))
    })

    # Karte
    stationen <- fread("stationen.csv", colClasses = c(station = "character"))
    stationen[, name := vapply(paste0("station.", station), tr, character(1))]
    if (requireNamespace("leaflet", quietly = TRUE)) {
      output$karte <- leaflet::renderLeaflet({
        s <- stationen
        farbe <- ifelse(s$typ == "Meteo", FARBEN[["orange"]], FARBEN[["blau"]])
        m <- leaflet::leaflet(s)
        m <- leaflet::addProviderTiles(m, "OpenTopoMap", group = "Topo")
        m <- leaflet::addTiles(m, group = "OSM")
        m <- leaflet::addCircleMarkers(m, lng = ~laenge, lat = ~breite, label = ~name, color = farbe,
                                       radius = 8, fillOpacity = 0.9, stroke = TRUE, weight = 2)
        leaflet::addLayersControl(m, baseGroups = c("Topo", "OSM"))
      })
    } else {
      output$tabelle <- renderTable(stationen[, .(Station = name, Breite = breite, Laenge = laenge)], digits = 5)
    }
  })
}
