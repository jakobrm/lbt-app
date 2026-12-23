# Datenverfuegbarkeit -------------------------------------------------------------
# Je Station eine Uebersicht: Zeilen = Parameter, Spalten = Tage, Farbe = Anteil gepruefter
# Werte (Flag 0) am erwarteten Tag. Grundlage sind die Tageswerte (Spalte abdeckung).

# Farbklassen fuer den Anteil gepruefter Werte: keine, < 50 %, 50-80 %, 80-95 %, >= 95 %
VERF_GRENZEN <- c(-0.01, 0.001, 0.5, 0.8, 0.95, 1)
VERF_FARBEN  <- c("#f7fafc", "#f6c453", "#b7e4c7", "#52b788", "#1b6e46")

verfuegbarkeit_ui <- function(id, params) {
  ns <- NS(id)
  stationen <- unique(params$station)
  # fillable = FALSE: die Grafik bekommt ihre volle Hoehe und die Seite scrollt
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 300,
      selectInput(ns("station"), tr("forschung.station"),
                  choices = setNames(stationen, tr(paste0("station.", stationen)))),
      selectInput(ns("jahr"), tr("verf.jahr"), choices = NULL),
      p(class = "lbt-hinweis", tr("verf.hinweis")),
      tags$table(class = "lbt-legende", lapply(seq_along(VERF_FARBEN), function(i)
        tags$tr(tags$td(span(class = "lbt-farbfeld", style = paste0("background:", VERF_FARBEN[i]))),
                tags$td(tr(paste0("verf.klasse", i))))))
    ),
    div(style = "overflow-x: auto;", plotOutput(ns("bild"), height = "auto", fill = FALSE)),
    h5(class = "mt-3", tr("verf.tabelle")),
    tableOutput(ns("tabelle"))
  )
}

verfuegbarkeit_server <- function(id, params) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$station, {
      idx <- lade_index()
      jahre <- sort(unique(idx$jahr[idx$typ == "tag" & idx$station == input$station]), decreasing = TRUE)
      updateSelectInput(session, "jahr", choices = c(jahre, setNames("alle", tr("verf.alle_jahre"))),
                        selected = jahre[1])
    })

    daten <- reactive({
      req(input$station, input$jahr)
      st <- input$station
      x <- lade_aggregiert("tag", st, if (input$jahr == "alle") NULL else input$jahr)
      p <- params[station == st][.N:1]   # umgekehrt, damit der erste Parameter oben steht
      if (is.null(x)) x <- data.table(datum = as.Date(character()), param_id = character(), abdeckung = numeric(), n = integer())
      # Anteil gepruefter Werte des Parameters selbst (n = Werte mit Flag 0); ohne Erwartung: 1, wenn Werte da sind
      x[, a := pmin(fifelse(!is.na(n_erwartet) & n_erwartet > 0, n / n_erwartet, fifelse(n > 0, 1, 0)), 1)]
      # neuere Aufbereitung liefert die Spalte verfuegbar (beruecksichtigt Ereignisdaten wie Niederschlag)
      if ("verfuegbar" %in% names(x)) x[!is.na(verfuegbar), a := verfuegbar]
      if (input$jahr == "alle") {
        von <- if (nrow(x)) min(x$datum) else Sys.Date(); bis <- if (nrow(x)) max(x$datum) else Sys.Date()
      } else {
        von <- as.Date(paste0(input$jahr, "-01-01")); bis <- as.Date(paste0(input$jahr, "-12-31"))
      }
      list(x = x, p = p, tage = seq(von, bis, by = "day"), st = st)
    })

    output$bild <- renderPlot({
      d <- daten()
      p <- d$p; tage <- d$tage
      m <- matrix(NA_real_, nrow = length(tage), ncol = nrow(p))
      zi <- match(d$x$datum, tage); si <- match(d$x$param_id, p$param_id)
      ok <- !is.na(zi) & !is.na(si)
      m[cbind(zi[ok], si[ok])] <- d$x$a[ok]
      m[is.na(m)] <- 0
      namen <- paste0(p$param_id, " ", param_name(p$station, p$param_id, params))
      op <- par(mar = c(3, 17, 1, 1), las = 1, cex.axis = 0.95)
      on.exit(par(op))
      image(x = seq_along(tage), y = seq_len(nrow(p)), z = m, col = VERF_FARBEN, breaks = VERF_GRENZEN,
            axes = FALSE, xlab = "", ylab = "", useRaster = TRUE)
      monate <- which(format(tage, "%d") == "01")
      if (length(monate) == 0) monate <- 1
      mn <- strsplit(tr("allg.monate"), ",")[[1]][as.integer(format(tage[monate], "%m"))]
      if (length(tage) > 400) mn <- paste(mn, format(tage[monate], "%y"))
      axis(1, at = monate, labels = mn, tick = TRUE)
      axis(2, at = seq_len(nrow(p)), labels = namen, tick = FALSE)
      abline(h = seq_len(nrow(p)) + 0.5, col = "white", lwd = 1)
      abline(v = monate - 0.5, col = "#cbd5e0", lwd = 0.5)
      box(col = "#cbd5e0")
    }, height = function() 60 + 24 * nrow(daten()$p), res = 96)

    output$tabelle <- renderTable({
      d <- daten(); x <- d$x; p <- d$p
      z <- x[, .(erster = if (any(n > 0)) format(min(datum[n > 0]), "%d.%m.%Y") else "",
                 letzter = if (any(n > 0)) format(max(datum[n > 0]), "%d.%m.%Y") else "",
                 tage_gut = sum(a >= 0.8)), by = param_id]
      z <- z[p[.N:1, .(param_id)], on = "param_id"]
      z[is.na(tage_gut), tage_gut := 0L]
      anteil <- round(100 * z$tage_gut / length(d$tage))
      out <- data.table(z$param_id, param_name(rep(d$st, nrow(z)), z$param_id, params),
                        z$erster, z$letzter, paste0(anteil, " %"))
      setnames(out, c(tr("dl.spalte_id"), tr("dl.spalte_name"), tr("verf.erster"), tr("verf.letzter"), tr("verf.anteil")))
      out
    }, striped = TRUE, spacing = "xs")
  })
}
