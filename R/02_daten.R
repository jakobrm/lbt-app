# Datenzugriff ------------------------------------------------------------------
# Die Aufbereitung (lbt_aufbereitung.R) erzeugt den Ordner app_daten mit index.csv.
# Quelle "lokal": direkt aus dem Ordner (zum Entwickeln auf dem eigenen PC).
# Quelle "github": aus dem privaten Repository, mit Token. Dateien werden zwischengespeichert
# und nur neu geladen, wenn sich ihre Pruefsumme im Index geaendert hat.

DATEN_QUELLE <- Sys.getenv("LBT_DATEN_QUELLE", "lokal")
DATEN_PFAD   <- Sys.getenv("LBT_DATEN_PFAD", "D:/Lainbachtal/LBT_daten/app_daten")
GITHUB_REPO  <- Sys.getenv("LBT_GITHUB_REPO", "")
CACHE_DIR    <- file.path(tempdir(), "lbt_cache")
INDEX_MAX_MIN <- 15   # Index hoechstens alle 15 Minuten neu laden

.speicher <- new.env()

hole_datei <- function(pfad, md5 = NA) {
  if (DATEN_QUELLE == "lokal") return(file.path(DATEN_PFAD, pfad))
  dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)
  ziel <- file.path(CACHE_DIR, paste0(if (is.na(md5)) "neu" else md5, "_", gsub("/", "__", pfad)))
  if (!is.na(md5) && file.exists(ziel)) return(ziel)
  req <- httr2::request(paste0("https://api.github.com/repos/", GITHUB_REPO, "/contents/", pfad))
  req <- httr2::req_headers(req, Accept = "application/vnd.github.raw+json",
                            `X-GitHub-Api-Version` = "2022-11-28")
  if (nzchar(Sys.getenv("GITHUB_PAT"))) req <- httr2::req_auth_bearer_token(req, Sys.getenv("GITHUB_PAT"))
  req <- httr2::req_retry(req, max_tries = 3)
  httr2::req_perform(req, path = ziel)
  ziel
}

lade_index <- function() {
  alt <- .speicher$index_zeit
  if (!is.null(alt) && difftime(Sys.time(), alt, units = "mins") < INDEX_MAX_MIN) return(.speicher$index)
  idx <- fread(hole_datei("index.csv"), colClasses = "character")
  .speicher$index <- idx
  .speicher$index_zeit <- Sys.time()
  idx
}

# Liest eine Datei aus dem Index (Parquet oder RDS), haelt sie im Arbeitsspeicher, solange die Pruefsumme gleich ist
lies <- function(pfad) {
  idx <- lade_index()
  md5 <- idx$md5[idx$pfad == pfad]   # $-Zugriff: hier ist pfad das Argument
  if (length(md5) == 0) return(NULL)
  schluessel <- paste0(pfad, "#", md5)
  if (!is.null(.speicher[[schluessel]])) return(.speicher[[schluessel]])
  datei <- hole_datei(pfad, md5)
  x <- if (grepl("\\.parquet$", pfad)) {
    as.data.table(nanoparquet::read_parquet(datei))
  } else if (grepl("\\.json$", pfad)) {
    return(.speicher[[schluessel]] <- jsonlite::fromJSON(datei))
  } else if (grepl("\\.rds$", pfad)) {
    as.data.table(readRDS(datei))
  } else {
    fread(datei, colClasses = "character", encoding = "UTF-8")
  }
  if ("datetime" %in% names(x)) attr(x$datetime, "tzone") <- "UTC"
  .speicher[[schluessel]] <- x
  x
}

# Metadaten
lade_parameter <- function() {
  p <- lies("meta/parameter.csv")
  p[, gaeste := toupper(gaeste) %in% c("TRUE", "WAHR")]
  p
}
lade_wartung <- function() lies("meta/wartung.csv")
lade_datenstand <- function() {
  d <- lies("meta/datenstand.csv")
  if (is.null(d)) return(NULL)
  d[, letzter_wert := as.POSIXct(letzter_wert, tz = "UTC")]
  d
}

# Stunden- oder Tageswerte fuer Stationen und Jahre
lade_aggregiert <- function(typ, stationen, jahre = NULL) {
  idx <- lade_index()
  # Auswahl als logischer Vektor ausserhalb von [ ], damit Spalten- und Argumentnamen nicht verwechselt werden
  sel <- idx$typ == typ & idx$station %in% stationen
  if (!is.null(jahre)) sel <- sel & idx$jahr %in% as.character(jahre)
  w <- idx[sel]
  if (nrow(w) == 0) return(NULL)
  x <- rbindlist(lapply(w$pfad, lies), use.names = TRUE, fill = TRUE)
  if (typ == "tag") x[, datum := as.Date(datum)]
  x
}

# Rohdaten (alle Werte mit Flag) fuer einen Parameter und Zeitraum
lade_roh <- function(station, param_id, von, bis) {
  idx <- lade_index()
  monate <- format(seq(as.Date(format(von - 1, "%Y-%m-01")), as.Date(bis), by = "month"), "%Y-%m")  # Monatsdateien sind in UTC
  sel <- idx$typ == "roh" & idx$station == station & idx$param_id == param_id & idx$monat %in% monate
  w <- idx[sel]
  if (nrow(w) == 0) return(NULL)
  x <- rbindlist(lapply(w$pfad, lies))
  st <- station; pa <- param_id
  x[, `:=`(station = st, param_id = pa)]
  t1 <- tag_beginn(von); t2 <- tag_beginn(bis + 1)
  x[datetime >= t1 & datetime < t2]
}

# Hilfsfunktion: Zeit + Wertspalten -> xts fuer dygraphs.
# dygraphs zeigt Zeiten sonst in der Zeitzone des Browsers. Damit ueberall Ortszeit Lainbachtal
# (MEZ/MESZ) erscheint, wird die Uhrzeit als "Wanduhrzeit" uebergeben und in UTC beschriftet
# (dazu in den Grafiken dyOptions(labelsUTC = TRUE)).
als_xts <- function(zeit, werte) {
  if (!inherits(zeit, "Date")) zeit <- as.POSIXct(format(zeit, "%Y-%m-%d %H:%M:%S", tz = ZEITZONE), tz = "UTC")
  xts::xts(werte, order.by = zeit)
}
