# Explicit library calls allow deployment tools to discover dependencies.
# Install dependencies during environment setup, never during app startup.
suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(gt)
  library(ggplot2)
  library(plotly)
  library(httr2)
  library(jsonlite)
  library(readr)
  library(Kendall)
  library(shinymanager)
  library(data.table)
  library(future)
  library(promises)
})

# Background process for data downloads and growth alerts so slow work never blocks sessions.
# I(1L): with a plain 1, future evaluates in this same process (sequentially) and the app freezes.
# Falls back to sequential evaluation if the host cannot start workers.
tryCatch(future::plan(future::multisession, workers = I(1L)),
  error = function(e) future::plan(future::sequential))

# Genera manifest.json
# Para publicar una aplicación Shiny en R desde GitHub, Connect Cloud necesita conocer sus dependencias. 
# Desde la raíz del proyecto ejecuta: rsconnect::writeManifest(appDir = ".")
