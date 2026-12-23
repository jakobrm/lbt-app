# Zugang zum Forschungsbereich --------------------------------------------------
# Die Passwoerter stehen NICHT im Code, sondern als Pruefsummen in der Umgebungsvariable
# LBT_ZUGAENGE (bei Posit Connect Cloud als "Secret"). Format: JSON-Liste, z. B.
#   [{"name":"intern","hash":"…","bis":""},
#    {"name":"Uni Beispiel","hash":"…","bis":"2027-06-30"}]
# "bis" leer = unbegrenzt gueltig, sonst gueltig bis einschliesslich diesem Tag.
# Optional "rolle":"admin" = zusaetzlich Reiter "Betrieb" und Flags im Explorer.
# Neue Eintraege erzeugt man mit zugang_erzeugen() (siehe ANLEITUNG_APP.md).

passwort_hash <- function(pw) {
  as.character(openssl::sha256(paste0("lbt-zugang:", enc2utf8(pw))))
}

lade_zugaenge <- function() {
  j <- Sys.getenv("LBT_ZUGAENGE", "")
  if (!nzchar(j)) return(data.table(name = character(), hash = character(), bis = character(), rolle = character()))
  z <- as.data.table(jsonlite::fromJSON(j))
  if (!"bis" %in% names(z)) z[, bis := ""]
  if (!"rolle" %in% names(z)) z[, rolle := ""]
  z[is.na(bis), bis := ""]
  z[is.na(rolle), rolle := ""]
  z
}

# Prueft ein Passwort. Ergebnis: list(ok, name, bis, grund)
zugang_pruefen <- function(pw, heute = Sys.Date()) {
  z <- lade_zugaenge()
  if (!nzchar(pw) || nrow(z) == 0) return(list(ok = FALSE, grund = "falsch"))
  treffer <- z[hash == passwort_hash(pw)]
  if (nrow(treffer) == 0) return(list(ok = FALSE, grund = "falsch"))
  t <- treffer[1]
  if (nzchar(t$bis) && as.Date(t$bis) < heute) return(list(ok = FALSE, grund = "abgelaufen", name = t$name))
  list(ok = TRUE, name = t$name, bis = t$bis, rolle = t$rolle)
}

# Hilfsfunktion fuer den eigenen PC: erzeugt einen Eintrag fuer LBT_ZUGAENGE.
# Beispiel: zugang_erzeugen("Uni Beispiel", "geheimes-passwort", bis = "2027-06-30")
zugang_erzeugen <- function(name, passwort, bis = "", rolle = "") {
  jsonlite::toJSON(list(name = name, hash = passwort_hash(passwort), bis = bis, rolle = rolle), auto_unbox = TRUE)
}

zugang_ui <- function(id) {
  ns <- NS(id)
  div(class = "lbt-login",
      card(card_header(tr("forschung.login_titel")),
           passwordInput(ns("pw"), tr("forschung.passwort")),
           actionButton(ns("los"), tr("forschung.anmelden"), class = "btn-primary"),
           uiOutput(ns("meldung"))))
}

# Gibt ein reactiveVal mit dem angemeldeten Zugang zurueck (NULL = nicht angemeldet)
zugang_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    angemeldet <- reactiveVal(NULL)
    versuche <- reactiveVal(0)
    meldung <- reactiveVal(NULL)
    pruefen <- function() {
      # Bremse gegen Durchprobieren: ab dem 5. Fehlversuch je Sitzung 3 Sekunden Wartezeit
      if (versuche() >= 5) Sys.sleep(3)
      r <- zugang_pruefen(input$pw)
      updateTextInput(session, "pw", value = "")
      if (isTRUE(r$ok)) { versuche(0); meldung(NULL); angemeldet(r) }
      else { versuche(versuche() + 1); meldung(tr(paste0("forschung.", r$grund))) }
    }
    observeEvent(input$los, pruefen())
    # Enter-Taste im Passwortfeld
    observeEvent(input$enter, pruefen())
    output$meldung <- renderUI({ m <- meldung(); if (!is.null(m)) div(class = "alert alert-danger mt-3", m) })
    angemeldet
  })
}
