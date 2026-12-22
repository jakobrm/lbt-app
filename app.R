# =============================================================================
# Lainbachtal Messdaten - Shiny-App
# Gaestebereich (offen) und Forschungsbereich (Passwort)
# Einstellungen ueber Umgebungsvariablen (siehe ANLEITUNG_APP.md):
#   LBT_DATEN_QUELLE  "lokal" oder "github"
#   LBT_DATEN_PFAD    bei "lokal": Ordner app_daten, z. B. D:/Lainbachtal/LBT_daten/app_daten
#   LBT_GITHUB_REPO   bei "github": z. B. jakobrm/lbt-daten
#   GITHUB_PAT        bei "github": Token mit Lesezugriff auf das Repository
#   LBT_ZUGAENGE      Passwoerter fuer den Forschungsbereich (verschluesselt, siehe R/zugang.R)
#   LBT_SPRACHE       "de" (Standard) oder "en"
# =============================================================================

# Die Dateien in R/ (Pakete, Texte, Daten, Module) laedt Shiny automatisch vorher.
shinyApp(ui = app_ui, server = app_server)
