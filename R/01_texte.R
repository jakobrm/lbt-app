# Texte und Uebersetzung --------------------------------------------------------
# Alle sichtbaren Texte stehen in texte.csv (Spalten: schluessel;de;en).
# Englisch einschalten: Umgebungsvariable LBT_SPRACHE = "en". Fehlt eine Uebersetzung, wird Deutsch gezeigt.

TEXTE <- fread("texte.csv", sep = ";", encoding = "UTF-8", colClasses = "character")
SPRACHE <- Sys.getenv("LBT_SPRACHE", "de")
if (!SPRACHE %in% names(TEXTE)) SPRACHE <- "de"

TEXT_DE <- setNames(TEXTE$de, TEXTE$schluessel)
TEXT_SP <- setNames(TEXTE[[SPRACHE]], TEXTE$schluessel)

tr <- function(schluessel, ...) {
  if (length(schluessel) != 1) return(vapply(schluessel, tr, character(1), ..., USE.NAMES = FALSE))
  if (!schluessel %in% names(TEXT_DE)) return(schluessel)
  t <- TEXT_SP[[schluessel]]
  if (is.na(t) || !nzchar(t)) t <- TEXT_DE[[schluessel]]
  if (length(list(...)) > 0) t <- sprintf(t, ...)
  t
}

# Anzeigename eines Parameters: Uebersetzung, sonst Name aus parameter.csv
param_name <- function(station, param_id, params) {
  vapply(seq_along(param_id), function(i) {
    k <- paste0("param.", station[i], ".", param_id[i])
    t <- tr(k)
    if (t != k) return(t)
    n <- params$name[params$station == station[i] & params$param_id == param_id[i]]
    if (length(n) == 0) param_id[i] else gsub("_", " ", n[1])
  }, character(1))
}

param_einheit <- function(station, param_id, params) {
  vapply(seq_along(param_id), function(i) {
    e <- params$einheit[params$station == station[i] & params$param_id == param_id[i]]
    e <- if (length(e) == 0) "" else e[1]
    c(degC = "\u00b0C", muS.cm = "\u00b5S/cm", "muS/cm" = "\u00b5S/cm", NN = "")[e] %||% e
  }, character(1))
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a

ZEITZONE <- "Europe/Berlin"
# Beginn eines Kalendertags (Ortszeit) als Zeitpunkt in UTC, passend zu den Daten (vermeidet tzone-Warnungen)
tag_beginn <- function(datum) {
  t <- as.POSIXct(format(datum), tz = ZEITZONE)
  attr(t, "tzone") <- "UTC"
  t
}
zeit_text <- function(t) format(t, "%d.%m.%Y %H:%M", tz = ZEITZONE)

# Zeitachse und Legende der dygraphs in der App-Sprache (Monatsnamen aus texte.csv).
# Die Zeiten sind als Wanduhrzeit in UTC kodiert (siehe als_xts), daher getUTC...
dy_zeitachse <- function(d) {
  monate <- jsonlite::toJSON(strsplit(tr("allg.monate"), ",")[[1]])
  achse <- sprintf("function(d, gran) {
    var m = %s; var z = function(n) { return (n < 10 ? '0' : '') + n; };
    if (gran >= Dygraph.MONTHLY) return m[d.getUTCMonth()] + ' ' + d.getUTCFullYear();
    if (gran >= Dygraph.DAILY || (d.getUTCHours() === 0 && d.getUTCMinutes() === 0))
      return d.getUTCDate() + '. ' + m[d.getUTCMonth()];
    return z(d.getUTCHours()) + ':' + z(d.getUTCMinutes()); }", monate)
  wert <- "function(ms) { var d = new Date(ms); var z = function(n) { return (n < 10 ? '0' : '') + n; };
    var t = z(d.getUTCDate()) + '.' + z(d.getUTCMonth() + 1) + '.' + d.getUTCFullYear();
    if (d.getUTCHours() !== 0 || d.getUTCMinutes() !== 0) t += ' ' + z(d.getUTCHours()) + ':' + z(d.getUTCMinutes());
    return t; }"
  dygraphs::dyAxis(d, "x", axisLabelFormatter = htmlwidgets::JS(achse), valueFormatter = htmlwidgets::JS(wert))
}
