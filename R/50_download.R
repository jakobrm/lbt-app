# Download fuer Forschende ----------------------------------------------------------
# Ablauf: Auswahl treffen -> "Daten zusammenstellen" (zeigt Umfang und Vorschau) -> "Herunterladen".
# Ergebnis ist eine ZIP-Datei mit der Datendatei und README.txt (Auswahl, Einheiten, Flags, Zitierhinweis).
# Inhalt der README: Funktion readme_text() unten, die Texte selbst stehen in texte.csv (Zeilen dl.lm_... und
# dl.zitierhinweis, dl.foerderung). Die Parameterliste kommt aus parameter.csv.

DL_ROH_MAX_PARAMTAGE <- 2000      # Rohdaten: Tage x Parameter hoechstens (1-Minuten-Werte sind gross)
DL_MAX_ZEILEN        <- 3e6       # Sicherheitsgrenze fuer den Arbeitsspeicher
XLSX_MAX_ZEILEN      <- 1048575   # Excel-Grenze

download_ui <- function(id, params) {
  ns <- NS(id)
  stationen <- unique(params$station)
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 340,
      selectInput(ns("stationen"), tr("dl.stationen"), multiple = TRUE,
                  choices = setNames(stationen, tr(paste0("station.", stationen))), selected = stationen[1]),
      selectizeInput(ns("param"), tr("dl.parameter"), choices = NULL, multiple = TRUE,
                     options = list(plugins = list("remove_button"))),
      div(class = "d-flex gap-2 mb-3",
          actionButton(ns("alle"), tr("dl.alle"), class = "btn-sm btn-outline-secondary"),
          actionButton(ns("keine"), tr("dl.keine"), class = "btn-sm btn-outline-secondary")),
      dateRangeInput(ns("zeitraum"), tr("verlauf.zeitraum"), start = Sys.Date() - 30, end = Sys.Date(),
                     language = SPRACHE, format = "dd.mm.yyyy", weekstart = 1, separator = "\u2013"),
      radioButtons(ns("agg"), tr("forschung.aggregation"),
                   choices = setNames(c("roh", "stunde", "tag"),
                                      c(tr("forschung.roh"), tr("forschung.stunde"), tr("forschung.tag"))),
                   selected = "stunde"),
      conditionalPanel(sprintf("input['%s'] == 'roh'", ns("agg")),
        checkboxGroupInput(ns("flags"), tr("dl.flags"),
                           choices = setNames(0:3, tr(paste0("forschung.flag", 0:3))), selected = 0),
        p(class = "lbt-hinweis", tr("dl.roh_hinweis", DL_ROH_MAX_PARAMTAGE))),
      conditionalPanel(sprintf("input['%s'] != 'roh'", ns("agg")),
        checkboxInput(ns("abdeckung"), tr("dl.abdeckung_spalten"), value = FALSE)),
      conditionalPanel(sprintf("input['%s'] != 'tag'", ns("agg")),
        radioButtons(ns("tz"), tr("dl.zeitzone"),
                     choices = setNames(c("UTC", "Europe/Berlin", "Etc/GMT-1"),
                                        c(tr("dl.tz_utc"), tr("dl.tz_berlin"), tr("dl.tz_mez"))))),
      radioButtons(ns("form"), tr("dl.form"),
                   choices = setNames(c("lang", "breit"), c(tr("dl.lang"), tr("dl.breit")))),
      selectInput(ns("format"), tr("dl.format"),
                  choices = setNames(c("csv_de", "csv_int", "xlsx", "parquet"),
                                     c(tr("dl.csv_de"), tr("dl.csv_int"), "Excel (.xlsx)", "Parquet"))),
      actionButton(ns("los"), tr("dl.zusammenstellen"), class = "btn-primary")
    ),
    uiOutput(ns("status")),
    uiOutput(ns("knopf")),
    div(style = "overflow-x: auto;", tableOutput(ns("vorschau"))),
    div(class = "lbt-zitat mt-4", strong(tr("dl.lm_zitieren")), p(zitierhinweis()),
        p(class = "lbt-hinweis", tr("dl.foerderung")))
  )
}

# Liest die Auswahl im Langformat (station, param_id, zeit, wert, ...)
download_daten <- function(stationen, param_keys, von, bis, agg, flags, tz = ZEITZONE) {
  # Zeitraum = Kalendertage in der gewaehlten Zeitzone
  t1 <- as.POSIXct(format(von), tz = tz); t2 <- as.POSIXct(format(bis + 1), tz = tz)
  attr(t1, "tzone") <- "UTC"; attr(t2, "tzone") <- "UTC"
  sel <- data.table(schluessel = param_keys)
  sel[, c("station", "param_id") := tstrsplit(schluessel, " ", fixed = TRUE)]
  sel <- sel[station %in% stationen]
  if (agg == "roh") {
    x <- rbindlist(lapply(seq_len(nrow(sel)), function(i) lade_roh(sel$station[i], sel$param_id[i], von - 1, bis + 1)),
                   use.names = TRUE, fill = TRUE)
    if (nrow(x)) x <- x[flag %in% as.integer(flags) & datetime >= t1 & datetime < t2]
    return(x)
  }
  jahre <- seq(as.integer(format(von - 1, "%Y")), as.integer(format(bis + 1, "%Y")))
  x <- lade_aggregiert(agg, unique(sel$station), jahre)
  if (is.null(x)) return(data.table())
  x <- x[paste(station, param_id) %in% sel$schluessel]
  if (agg == "tag") x[datum >= von & datum <= bis] else x[datetime >= t1 & datetime < t2]
}

# Bringt die Daten in die Ausgabeform (Spaltennamen, Zeitzone, lang/breit)
download_tabelle <- function(x, agg, tz, form, abdeckung, params, fuer_excel = FALSE) {
  x <- copy(x)
  if (agg == "tag") {
    x[, zeit := datum]
  } else if (fuer_excel) {
    # Excel kennt keine Zeitzonen: Wanduhrzeit der gewaehlten Zone als Datum/Uhrzeit
    x[, zeit := as.POSIXct(format(datetime, "%Y-%m-%d %H:%M:%S", tz = tz), tz = "UTC")]
  } else {
    x[, zeit := format(datetime, "%Y-%m-%d %H:%M", tz = tz)]
  }
  # Mittelwerte auf 4 Nachkommastellen runden (Rohdaten bleiben unveraendert)
  if (agg != "roh") x[, value := round(value, 4)]
  if ("abdeckung" %in% names(x)) x[, abdeckung := round(abdeckung, 3)]
  x[, parameter := param_name(station, param_id, params)]
  x[, einheit := param_einheit(station, param_id, params)]
  spalten <- c("station", "param_id", "parameter", "einheit", "zeit", "value")
  if (agg == "roh") spalten <- c(spalten, "flag", "source")
  if (agg != "roh" && abdeckung) spalten <- c(spalten, "n", "n_erwartet", "abdeckung")
  x <- x[, ..spalten]
  setnames(x, c("value", "source"), c("wert", "quelle"), skip_absent = TRUE)
  # Reihenfolge wie in parameter.csv
  x[, rang := match(paste(station, param_id), paste(params$station, params$param_id))]
  setorder(x, rang, zeit)
  x[, rang := NULL]
  if (form == "lang") return(x)
  # breit: eine Zeile je Zeitpunkt, eine Spalte je Station/Parameter (+ Flag bzw. Abdeckung)
  x[, spalte := paste0(station, "_", param_id)]
  werte <- intersect(c("wert", "flag", "abdeckung"), names(x))
  w <- dcast(x, zeit ~ spalte, value.var = werte, sep = "_")
  if (length(werte) == 1) setnames(w, -1, paste0("wert_", names(w)[-1]))
  # Spalten je Parameter zusammenhalten: Wert, dann Flag bzw. Abdeckung
  reihen <- unique(x$spalte)
  neu <- c("zeit", unlist(lapply(reihen, function(r) intersect(paste0(werte, "_", r), names(w)))))
  setcolorder(w, neu)
  setnames(w, sub("^wert_", "", names(w)))
  w
}

readme_text <- function(auswahl, params, zeilen) {
  p <- params[paste(station, param_id) %in% auswahl$param]
  ptab <- paste0("  ", formatC(p$station, width = -12), formatC(p$param_id, width = -6),
                 formatC(param_name(p$station, p$param_id, params), width = -32),
                 param_einheit(p$station, p$param_id, params), "  (", p$aggregation, ")")
  ds <- lade_datenstand()
  c(tr("dl.lm_titel"), strrep("=", nchar(tr("dl.lm_titel"))), "",
    paste0(tr("dl.lm_erstellt"), ": ", format(Sys.time(), "%d.%m.%Y %H:%M", tz = ZEITZONE)),
    if (!is.null(ds)) paste0(tr("allg.datenstand"), ": ", zeit_text(max(ds$letzter_wert))),
    paste0(tr("verlauf.zeitraum"), ": ", format(auswahl$von, "%d.%m.%Y"), " - ", format(auswahl$bis, "%d.%m.%Y")),
    paste0(tr("forschung.aggregation"), ": ", tr(paste0("forschung.", auswahl$agg))),
    if (auswahl$agg == "roh") paste0(tr("dl.flags"), ": ", paste(auswahl$flags, collapse = ", ")),
    if (auswahl$agg != "tag") paste0(tr("dl.zeitzone"), ": ", auswahl$tz, "  ", tr("dl.lm_zeit_hinweis")),
    paste0(tr("dl.lm_zeilen"), ": ", zeilen), "",
    tr("dl.lm_parameter"), ptab, "",
    tr("dl.lm_flags"), paste0("  ", tr(paste0("forschung.flag", 0:3))), "",
    strwrap(tr(paste0("dl.lm_agg_", if (auswahl$agg == "roh") "roh" else "agg")), 90), "",
    tr("dl.lm_zitieren"), strwrap(zitierhinweis(), 90, prefix = "  "), "",
    tr("dl.lm_foerderung"), strwrap(tr("dl.foerderung"), 90, prefix = "  "))
}

# Zitierhinweis mit aktuellem Jahr und Abrufdatum
zitierhinweis <- function(jetzt = Sys.time()) {
  tr("dl.zitierhinweis", format(jetzt, "%Y", tz = ZEITZONE), format(jetzt, "%d.%m.%Y", tz = ZEITZONE))
}

download_server <- function(id, params, zugang) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    param_wahl <- reactive({
      p <- params[station %in% input$stationen]
      if (nrow(p) == 0) return(character())
      setNames(paste(p$station, p$param_id),
               paste0(p$station, " ", p$param_id, " \u2013 ", param_name(p$station, p$param_id, params)))
    })
    observeEvent(input$stationen, {
      w <- param_wahl()
      updateSelectizeInput(session, "param", choices = w, selected = intersect(isolate(input$param), w))
    }, ignoreNULL = FALSE)
    observeEvent(input$alle, updateSelectizeInput(session, "param", selected = param_wahl()))
    observeEvent(input$keine, updateSelectizeInput(session, "param", selected = character()))

    meldung <- reactiveVal(NULL)
    paket <- reactiveVal(NULL)
    # Jede Aenderung der Auswahl macht ein zusammengestelltes Paket ungueltig
    observeEvent(list(input$stationen, input$param, input$zeitraum, input$agg, input$flags,
                      input$abdeckung, input$tz, input$form, input$format), paket(NULL), ignoreInit = TRUE)

    observeEvent(input$los, {
      paket(NULL); meldung(NULL)
      auswahl <- list(stationen = input$stationen, param = input$param, von = input$zeitraum[1],
                      bis = input$zeitraum[2], agg = input$agg, flags = input$flags,
                      tz = if (input$agg == "tag") "" else input$tz, form = input$form, format = input$format,
                      abdeckung = isTRUE(input$abdeckung))
      if (length(auswahl$param) == 0) return(meldung(tr("dl.keine_parameter")))
      if (is.na(auswahl$von) || is.na(auswahl$bis) || auswahl$von > auswahl$bis) return(meldung(tr("dl.zeitraum_falsch")))
      if (auswahl$agg == "roh") {
        if (length(auswahl$flags) == 0) return(meldung(tr("dl.keine_flags")))
        pt <- (as.numeric(auswahl$bis - auswahl$von) + 1) * length(auswahl$param)
        if (pt > DL_ROH_MAX_PARAMTAGE) return(meldung(tr("dl.roh_zu_gross", DL_ROH_MAX_PARAMTAGE)))
      }
      x <- withProgress(message = tr("dl.lade"), value = 0.3,
                        download_daten(auswahl$stationen, auswahl$param, auswahl$von, auswahl$bis,
                                       auswahl$agg, auswahl$flags, if (auswahl$agg == "tag") ZEITZONE else auswahl$tz))
      if (nrow(x) == 0) return(meldung(tr("allg.keine_daten")))
      if (nrow(x) > DL_MAX_ZEILEN) return(meldung(tr("dl.zu_gross")))
      tab <- download_tabelle(x, auswahl$agg, auswahl$tz, auswahl$form, auswahl$abdeckung, params,
                              fuer_excel = auswahl$format == "xlsx")
      if (auswahl$format == "xlsx" && nrow(tab) > XLSX_MAX_ZEILEN) return(meldung(tr("dl.excel_zu_gross")))
      if (auswahl$format == "parquet" && !requireNamespace("nanoparquet", quietly = TRUE))
        return(meldung("Parquet: Paket nanoparquet fehlt"))
      paket(list(tab = tab, auswahl = auswahl))
    })

    output$status <- renderUI({
      m <- meldung()
      if (!is.null(m)) return(div(class = "alert alert-warning", m))
      pk <- paket()
      if (is.null(pk)) return(p(class = "text-muted", tr("dl.anleitung")))
      div(class = "alert alert-success",
          tr("dl.bereit", formatC(nrow(pk$tab), format = "d", big.mark = if (SPRACHE == "de") "." else ",", decimal.mark = if (SPRACHE == "de") "," else "."), ncol(pk$tab)))
    })
    output$knopf <- renderUI({
      if (is.null(paket())) return(NULL)
      div(class = "mb-3", downloadButton(ns("datei"), tr("dl.herunterladen"), class = "btn-success"))
    })
    output$vorschau <- renderTable({
      pk <- paket(); req(pk)
      v <- head(pk$tab, 10)
      if ("zeit" %in% names(v) && inherits(v$zeit, c("POSIXct", "Date"))) v[, zeit := format(zeit)]
      v
    }, striped = TRUE, spacing = "xs", caption = tr("dl.vorschau"), caption.placement = "top")

    output$datei <- downloadHandler(
      filename = function() {
        pk <- paket()
        paste0("lainbachtal_", pk$auswahl$agg, "_", format(pk$auswahl$von, "%Y%m%d"), "-",
               format(pk$auswahl$bis, "%Y%m%d"), ".zip")
      },
      content = function(file) {
        pk <- paket(); a <- pk$auswahl
        ordner <- file.path(tempdir(), paste0("dl_", as.integer(Sys.time()), "_", sample.int(1e6, 1)))
        dir.create(ordner)
        on.exit(unlink(ordner, recursive = TRUE), add = TRUE)
        name <- paste0("lainbachtal_", a$agg)
        datei <- switch(a$format,
          csv_de  = { f <- file.path(ordner, paste0(name, ".csv"))
                      fwrite(pk$tab, f, sep = ";", dec = ",", na = "", bom = TRUE); f },
          csv_int = { f <- file.path(ordner, paste0(name, ".csv"))
                      fwrite(pk$tab, f, sep = ",", dec = ".", na = ""); f },
          xlsx    = { f <- file.path(ordner, paste0(name, ".xlsx"))
                      writexl::write_xlsx(list(daten = pk$tab), f); f },
          parquet = { f <- file.path(ordner, paste0(name, ".parquet"))
                      nanoparquet::write_parquet(as.data.frame(pk$tab), f); f })
        lm <- file.path(ordner, "README.txt")
        writeLines(enc2utf8(readme_text(a, params, nrow(pk$tab))), lm, useBytes = TRUE)
        # zip arbeitet im Datenordner (robust, auch wenn das Arbeitsverzeichnis nicht lesbar ist)
        alt <- getwd()
        setwd(ordner)
        on.exit(if (!is.null(alt)) setwd(alt), add = TRUE, after = FALSE)
        zip::zip(file, files = basename(c(datei, lm)))
        # Protokoll (sichtbar in den Logs von Connect Cloud): wer hat was heruntergeladen
        z <- zugang()
        message(sprintf("DOWNLOAD zugang=%s agg=%s zeitraum=%s..%s parameter=%d zeilen=%d format=%s",
                        if (is.null(z)) "?" else z$name, a$agg, a$von, a$bis, length(a$param), nrow(pk$tab), a$format))
      }
    )
  })
}
