# App auf dem eigenen PC starten (zum Testen), mit den Daten aus dem lokalen Ordner app_daten.
# Testpasswort fuer den Forschungsbereich: test
Sys.setenv(
  LBT_DATEN_QUELLE = "lokal",
  LBT_DATEN_PFAD   = "D:/Lainbachtal/LBT_daten/app_daten",
  LBT_ZUGAENGE     = sprintf('[{"name":"Test lokal","hash":"%s","bis":""}]',
                             openssl::sha256("lbt-zugang:test"))
)
# Ordner dieser Datei (in RStudio automatisch, sonst vorher setwd() auf den App-Ordner)
app_ordner <- tryCatch(dirname(rstudioapi::getSourceEditorContext()$path), error = function(e) getwd())
shiny::runApp(app_ordner, launch.browser = TRUE)
