# Betrieb (nur Rolle admin) -------------------------------------------------------
# Zeigt den letzten Lauf der Aufbereitung, Sensorwarnungen und die Zugaenge.
# Grundlage: meta/status.json und meta/warnungen.csv, die die Aufbereitung bei jedem Lauf schreibt.
# Das Alter der Werte wird hier live berechnet, damit auch ein Ausfall der Aufbereitung auffaellt.

LAUF_GELB_H <- 26   # Aufbereitung laeuft taeglich: ab 26 h ohne Lauf gelb, ab 50 h rot
LAUF_ROT_H  <- 50
AMPEL <- c("#2f855a", "#d69e2e", "#c53030")   # 0 ok, 1 Warnung, 2 Alarm

ampel <- function(stufe, text = NULL) {
  span(class = "lbt-ampel", style = paste0("background:", AMPEL[stufe + 1]),
       if (is.null(text)) c("OK", tr("betrieb.warnung"), tr("betrieb.alarm"))[stufe + 1] else text)
}

betrieb_ui <- function(id) {
  ns <- NS(id)
  # fill = FALSE: Karten so hoch wie ihr Inhalt, die Seite scrollt (sonst teilen sich die Karten die Fensterhoehe)
  div(class = "lbt-betrieb",
    div(class = "mt-3 mb-2", uiOutput(ns("zusammenfassung"))),
    uiOutput(ns("meldungen")),
    card(fill = FALSE, card_header(tr("betrieb.lauf")), uiOutput(ns("lauf"))),
    card(fill = FALSE, card_header(tr("betrieb.sensoren")), uiOutput(ns("sensoren"))),
    card(fill = FALSE, card_header(tr("betrieb.zugaenge")), uiOutput(ns("zugaenge")))
  )
}

# Anteil als Text; NA = in diesem Zeitraum keine Werte
pct_text <- function(a) if (is.na(a)) "\u2013" else paste0(round(100 * a), " %")

# Bewertung der Sensoren (eine Zeile je Station/Parameter, mit Stufe und Gruenden)
sensoren_bewerten <- function(k, params, jetzt = Sys.time()) {
  if (is.null(k) || nrow(k) == 0) return(NULL)
  k <- copy(k)
  num <- c("letzter_wert", "anteil_flag12_24h", "anteil_flag12_7d", "alter_gelb_h", "alter_rot_h",
           "flag_gelb", "flag_rot", "grenze_stufe", "n_24h", "n_7d")
  for (n in intersect(num, names(k))) set(k, j = n, value = suppressWarnings(as.numeric(k[[n]])))
  k[, letzter_zeitpunkt := as.POSIXct(letzter_zeitpunkt, tz = "UTC")]
  # Sendet eine ganze Station nicht, gibt es EINE Zeile fuer die Station (siehe stationen_bewerten).
  # Je Parameter zaehlt nur der Rueckstand gegenueber dem neuesten Wert der Station.
  k[, alter_h := as.numeric(difftime(max(letzter_zeitpunkt), letzter_zeitpunkt, units = "hours")), by = station]
  k[, s_alter := fifelse(alter_h > alter_rot_h, 2L, fifelse(alter_h > alter_gelb_h, 1L, 0L))]
  k[, anteil := pmax(fcoalesce(anteil_flag12_24h, 0), fcoalesce(anteil_flag12_7d, 0))]
  k[, s_flag := fifelse(anteil >= flag_rot, 2L, fifelse(anteil >= flag_gelb, 1L, 0L))]
  k[, stufe := pmax(s_alter, s_flag, fcoalesce(as.integer(grenze_stufe), 0L))]
  k[, gruende := mapply(function(sa, ah, sf, a24, a7, gr) {
    g <- character()
    if (sa > 0) g <- c(g, tr("betrieb.grund_rueckstand", round(ah)))
    if (sf > 0) g <- c(g, tr("betrieb.grund_flags", pct_text(a24), pct_text(a7)))
    if (nzchar(gr)) g <- c(g, gr)
    paste(g, collapse = "; ")
  }, s_alter, alter_h, s_flag, anteil_flag12_24h, anteil_flag12_7d, fcoalesce(grenze, ""))]
  k[, name := param_name(station, param_id, params)]
  k[, einheit := param_einheit(station, param_id, params)]
  setorder(k, -stufe, station, param_id)
  k
}

# Je Station: Alter des neuesten Werts gegenueber jetzt
stationen_bewerten <- function(k, jetzt = Sys.time()) {
  if (is.null(k) || nrow(k) == 0) return(NULL)
  s <- k[, .(letzter = max(letzter_zeitpunkt), gelb = alter_gelb_h[1], rot = alter_rot_h[1]), by = station]
  s[, alter_h := as.numeric(difftime(jetzt, letzter, units = "hours"))]
  s[, stufe := fifelse(alter_h > rot, 2L, fifelse(alter_h > gelb, 1L, 0L))]
  s
}

betrieb_server <- function(id, params, zugang) {
  moduleServer(id, function(input, output, session) {
    takt <- reactiveTimer(5 * 60 * 1000)
    admin <- reactive(ist_admin(zugang()))

    status <- reactive({
      req(admin()); takt()
      tryCatch(lies("meta/status.json"), error = function(e) NULL)
    })
    sensoren <- reactive({
      req(admin()); takt()
      sensoren_bewerten(tryCatch(lies("meta/warnungen.csv"), error = function(e) NULL), params)
    })
    lauf_stufe <- reactive({
      s <- status(); if (is.null(s)) return(2L)
      alter <- as.numeric(difftime(Sys.time(), as.POSIXct(s$lauf, tz = "UTC"), units = "hours"))
      max(if (alter > LAUF_ROT_H) 2L else if (alter > LAUF_GELB_H) 1L else 0L,
          if (length(s$fehler) > 0) 2L else 0L)
    })

    output$zusammenfassung <- renderUI({
      req(admin())
      k <- sensoren()
      st <- stationen_bewerten(k)
      n2 <- if (is.null(k)) 0 else sum(k$stufe == 2) + sum(st$stufe == 2)
      n1 <- if (is.null(k)) 0 else sum(k$stufe == 1) + sum(st$stufe == 1)
      div(class = "d-flex gap-2 align-items-center",
          strong(tr("betrieb.lauf"), ":"), ampel(lauf_stufe()),
          strong(class = "ms-3", tr("betrieb.sensoren"), ":"),
          ampel(2, paste(n2, tr("betrieb.alarm"))), ampel(1, paste(n1, tr("betrieb.warnung"))))
    })

    # Alle Alarme und Warnungen als kurze Liste direkt unter der Zusammenfassung
    output$meldungen <- renderUI({
      req(admin())
      k <- sensoren()
      if (is.null(k)) return(NULL)
      st <- stationen_bewerten(k)
      m_st <- lapply(which(st$stufe > 0), function(i) with(st[i], tags$li(
        ampel(stufe), " ", strong(tr(paste0("station.", station))), ": ",
        tr("betrieb.station_letzter", zeit_text(letzter), round(alter_h)))))
      m_se <- lapply(which(k$stufe > 0), function(i) with(k[i], tags$li(
        ampel(stufe), " ", strong(tr(paste0("station.", station))), " ", param_id, " ", name, ": ", gruende)))
      if (length(m_st) + length(m_se) == 0)
        return(div(class = "alert alert-success", tr("betrieb.alles_ok")))
      card(fill = FALSE, class = "border-warning",
           card_header(tr("betrieb.meldungen")),
           tags$ul(class = "list-unstyled mb-0 lbt-meldungen", m_st, m_se))
    })

    output$lauf <- renderUI({
      req(admin())
      s <- status()
      if (is.null(s)) return(div(class = "alert alert-danger", tr("betrieb.kein_status")))
      t <- as.POSIXct(s$lauf, tz = "UTC")
      alter <- as.numeric(difftime(Sys.time(), t, units = "hours"))
      log <- unlist(s$log)
      tagList(
        p(ampel(lauf_stufe()), " ", tr("betrieb.letzter_lauf", zeit_text(t), round(alter))),
        if (length(s$fehler) > 0) div(class = "alert alert-danger", tr("betrieb.fehler_in", paste(unlist(s$fehler), collapse = ", "))),
        # wichtige Zeilen hervorheben, ganzes Protokoll aufklappbar
        tags$ul(lapply(grep("FEHLER|Fehler|verworfen|Zukunft|neu|geladen|Pluvio|Ende", log, value = TRUE), tags$li)),
        tags$details(tags$summary(tr("betrieb.protokoll")), tags$pre(class = "lbt-log", paste(log, collapse = "\n")))
      )
    })

    output$sensoren <- renderUI({
      req(admin())
      k <- sensoren()
      if (is.null(k)) return(div(class = "alert alert-danger", tr("betrieb.kein_status")))
      kopf <- tags$tr(lapply(c("", tr("forschung.station"), tr("dl.spalte_id"), tr("dl.spalte_name"),
                               tr("betrieb.letzter_wert"), tr("betrieb.zeitpunkt"), tr("betrieb.flags_24h_7d"),
                               tr("betrieb.hinweis")), tags$th))
      zeilen <- lapply(seq_len(nrow(k)), function(i) with(k[i], tags$tr(
        tags$td(ampel(stufe)), tags$td(station), tags$td(param_id), tags$td(name),
        tags$td(paste(zahl(letzter_wert, 2), einheit)), tags$td(zeit_text(letzter_zeitpunkt)),
        tags$td(paste0(pct_text(anteil_flag12_24h), " / ", pct_text(anteil_flag12_7d))),
        tags$td(gruende))))
      st <- stationen_bewerten(k)
      st_zeilen <- lapply(seq_len(nrow(st)), function(i) with(st[i], p(
        ampel(stufe), " ", strong(tr(paste0("station.", station))), ": ",
        tr("betrieb.station_letzter", zeit_text(letzter), round(alter_h)))))
      tagList(st_zeilen,
              p(class = "lbt-hinweis", tr("betrieb.sensoren_hinweis")),
              div(style = "overflow-x:auto", tags$table(class = "table table-sm", tags$thead(kopf), tags$tbody(zeilen))))
    })

    output$zugaenge <- renderUI({
      req(admin())
      z <- lade_zugaenge()
      if (nrow(z) == 0) return(NULL)
      heute <- Sys.Date()
      zeilen <- lapply(seq_len(nrow(z)), function(i) {
        bis <- z$bis[i]
        rest <- if (nzchar(bis)) as.numeric(as.Date(bis) - heute) else NA
        stufe <- if (is.na(rest)) 0L else if (rest < 0) 2L else if (rest <= 30) 1L else 0L
        tags$tr(tags$td(ampel(stufe, if (is.na(rest)) tr("betrieb.unbegrenzt") else if (rest < 0) tr("betrieb.abgelaufen")
                                     else tr("betrieb.tage_rest", rest))),
                tags$td(z$name[i]), tags$td(z$rolle[i]),
                tags$td(if (nzchar(bis)) format(as.Date(bis), "%d.%m.%Y") else "\u2013"))
      })
      tagList(tags$table(class = "table table-sm",
                         tags$thead(tags$tr(lapply(c("", "Name", tr("betrieb.rolle"), tr("betrieb.bis")), tags$th))),
                         tags$tbody(zeilen)),
              p(class = "lbt-hinweis", tr("betrieb.zugaenge_hinweis")))
    })
  })
}
