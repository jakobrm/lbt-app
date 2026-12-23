# Forschungsbereich -------------------------------------------------------------
# Wird erst nach erfolgreicher Anmeldung erzeugt (die Inhalte liegen vorher nicht im Browser).
# Reiter: Explorer, Datenverfuegbarkeit (40_verfuegbarkeit.R), Download (50_download.R),
# Betrieb (60_betrieb.R, nur Rolle admin), Referenztabellen.

ROH_MAX_TAGE <- 62

forschung_ui <- function(id, params, zugang) {
  ns <- NS(id)
  stationen <- unique(params$station)
  tagList(
    div(class = "d-flex justify-content-between align-items-center mb-2",
        span(class = "text-muted", tr("forschung.angemeldet", zugang$name),
             if (nzchar(zugang$bis %||% "")) paste0("(", tr("forschung.gueltig_bis", format(as.Date(zugang$bis), "%d.%m.%Y")), ")")),
        actionButton(ns("abmelden"), tr("forschung.abmelden"), class = "btn-sm btn-outline-secondary")),
    navset_card_underline(
      nav_panel(tr("forschung.explorer"),
        layout_sidebar(
          sidebar = sidebar(width = 300,
            selectInput(ns("station"), tr("forschung.station"),
                        choices = setNames(stationen, vapply(paste0("station.", stationen), tr, character(1)))),
            selectizeInput(ns("param"), tr("forschung.parameter"), choices = NULL, multiple = TRUE,
                           options = list(maxItems = 4)),
            radioButtons(ns("agg"), tr("forschung.aggregation"),
                         choices = setNames(c("roh", "stunde", "tag"),
                                            c(tr("forschung.roh"), tr("forschung.stunde"), tr("forschung.tag"))),
                         selected = "stunde"),
            dateRangeInput(ns("zeitraum"), tr("verlauf.zeitraum"), start = Sys.Date() - 30, end = Sys.Date(),
                           language = SPRACHE, format = "dd.mm.yyyy", weekstart = 1, separator = "\u2013"),
            conditionalPanel(sprintf("input['%s'] == 'roh'", ns("agg")),
              checkboxGroupInput(ns("flags"), tr("forschung.flags"),
                                 choices = setNames(0:3, vapply(paste0("forschung.flag", 0:3), tr, character(1))),
                                 selected = 0:3)),
            actionButton(ns("zeichnen"), tr("forschung.zeichnen"), class = "btn-primary")
          ),
          uiOutput(ns("hinweis")),
          dygraphOutput(ns("grafik"), height = "460px")
        )),
      nav_panel(tr("forschung.verfuegbarkeit"), verfuegbarkeit_ui(ns("verf"), params)),
      nav_panel(tr("forschung.download"), download_ui(ns("dl"), params)),
      if (ist_admin(zugang)) nav_panel(tr("betrieb.titel"), betrieb_ui(ns("betrieb"))),
      nav_panel(tr("forschung.referenz"),
        h5(class = "mt-3", "parameter.csv"), tableOutput(ns("t_param")),
        h5("wartung.csv"), tableOutput(ns("t_wartung")))
    )
  )
}

FLAG_FARBEN <- c("#dd6b20", "#c53030", "#805ad5")   # Flag 1 verdaechtig, 2 falsch, 3 Wartung
ist_admin <- function(z) !is.null(z) && identical(z$rolle, "admin")

forschung_server <- function(id, params, zugang, abmelden) {
  moduleServer(id, function(input, output, session) {
    betrieb_server("betrieb", params, zugang)
    verfuegbarkeit_server("verf", params)
    download_server("dl", params, zugang)
    observeEvent(input$abmelden, abmelden())

    observeEvent(input$station, {
      p <- params[station == input$station]
      updateSelectizeInput(session, "param",
                           choices = setNames(p$param_id, paste0(p$param_id, " \u2013 ", param_name(p$station, p$param_id, params),
                                                                 " (", param_einheit(p$station, p$param_id, params), ")")),
                           selected = p$param_id[1])
    })

    hinweis <- reactiveVal(NULL)
    output$hinweis <- renderUI({ h <- hinweis(); if (!is.null(h)) div(class = "alert alert-info", h) })

    daten <- eventReactive(input$zeichnen, {
      hinweis(NULL)
      st <- input$station; pa <- input$param; von <- input$zeitraum[1]; bis <- input$zeitraum[2]
      req(length(pa) > 0, von <= bis)
      jahre <- seq(as.integer(format(von, "%Y")), as.integer(format(bis, "%Y")))
      if (input$agg == "roh") {
        if (as.numeric(bis - von) + 1 > ROH_MAX_TAGE) {
          hinweis(tr("forschung.roh_limit", ROH_MAX_TAGE)); return(NULL)
        }
        x <- rbindlist(lapply(pa, function(p) lade_roh(st, p, von, bis)))
        if (nrow(x)) x <- x[flag %in% as.integer(input$flags)]
        zeit <- "datetime"
      } else {
        x <- lade_aggregiert(input$agg, st, jahre)
        if (is.null(x)) return(NULL)
        zeit <- if (input$agg == "tag") "datum" else "datetime"
        x <- x[param_id %in% pa]
        x <- if (zeit == "datum") x[datum >= von & datum <= bis]
             else x[datetime >= tag_beginn(von) & datetime < tag_beginn(bis + 1)]
      }
      list(x = x, zeit = zeit, st = st, pa = pa)
    })

    output$grafik <- renderDygraph({
      d <- daten(); req(d)
      validate(need(nrow(d$x) > 0, tr("allg.keine_daten")))
      w <- breit(d$x, d$zeit, paste(d$st, d$pa))
      einh <- param_einheit(rep(d$st, length(d$pa)), d$pa, params)
      namen <- paste0(param_name(rep(d$st, length(d$pa)), d$pa, params), " (", einh, ")")
      setnames(w, -1, namen)
      # bis zu zwei Einheiten: erste Einheit links, zweite rechts
      e <- unique(einh)
      if (length(e) > 2) {
        hinweis(tr("forschung.zu_viele_einheiten"))
        behalten <- einh %in% e[1:2]
        w <- w[, c(TRUE, behalten), with = FALSE]; einh <- einh[behalten]; namen <- namen[behalten]
      }
      farben <- c("#2b6cb0", "#319795", "#2f855a", "#4a5568")   # ohne Orange/Rot/Lila (Flag-Farben)
      achse <- ifelse(einh == e[1], "y", "y2")
      roh <- d$zeit == "datetime" && input$agg == "roh"
      # Admin: Werte mit Flag 1-3 zusaetzlich als farbige Punkte
      extra <- list()
      if (roh && ist_admin(zugang())) {
        pa_beh <- d$pa[match(namen, paste0(param_name(rep(d$st, length(d$pa)), d$pa, params), " (",
                                           param_einheit(rep(d$st, length(d$pa)), d$pa, params), ")"))]
        for (i in seq_along(pa_beh)) for (k in 1:3) {
          f <- d$x[param_id == pa_beh[i] & flag == k, .(datetime, value)]
          if (nrow(f) == 0) next
          sp <- paste0(namen[i], " ", tr(paste0("forschung.flag", k)))
          w[f, on = "datetime", (sp) := i.value]
          extra[[sp]] <- list(achse = achse[i], farbe = FLAG_FARBEN[k])
        }
      }
      z <- als_xts(w[[1]], as.matrix(w[, -1]))
      g <- dygraph(z)
      g <- dyOptions(g, labelsUTC = TRUE, connectSeparatedPoints = FALSE, gridLineColor = "#e2e8f0",
                     drawPoints = roh, pointSize = 1.5)
      for (i in seq_along(namen)) g <- dySeries(g, namen[i], axis = achse[i], color = farben[i])
      for (sp in names(extra)) g <- dySeries(g, sp, axis = extra[[sp]]$achse, color = extra[[sp]]$farbe,
                                             strokeWidth = 0, drawPoints = TRUE, pointSize = 3.5)
      g <- dyAxis(g, "y", label = e[1])
      if (length(e) > 1) g <- dyAxis(g, "y2", label = e[2], independentTicks = TRUE)
      g <- dy_zeitachse(g)
      g <- dyLegend(g, show = "always", width = 500)
      dyRangeSelector(g, height = 25)
    })

    output$t_param <- renderTable(params, striped = TRUE, spacing = "xs")
    output$t_wartung <- renderTable(lade_wartung(), striped = TRUE, spacing = "xs")
  })
}
