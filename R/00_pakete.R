# Pakete. Shiny laedt alle Dateien im Ordner R/ automatisch (alphabetisch) vor app.R.
library(shiny)
library(bslib)
library(data.table)
library(dygraphs)
library(xts)

# Nur ueber paket::funktion genutzt (hier genannt, damit writeManifest sie sicher erfasst):
# httr2, jsonlite, openssl, nanoparquet, writexl, zip, leaflet
if (FALSE) { library(httr2); library(jsonlite); library(openssl); library(nanoparquet); library(writexl); library(zip); library(leaflet) }
