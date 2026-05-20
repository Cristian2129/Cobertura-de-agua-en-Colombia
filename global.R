# ══════════════════════════════════════════════════════════════════════════════
#  global.R — Paquetes, módulos y carga de datos
# ══════════════════════════════════════════════════════════════════════════════

# ── 0. PAQUETES ───────────────────────────────────────────────────────────────
required_pkgs <- c(
  "shiny", "bslib", "shinycssloaders", "shinyjs",
  "sf", "spdep", "gstat", "sp", "rnaturalearth", "rnaturalearthdata",
  "ranger",
  "leaflet",
  "ggplot2", "plotly", "corrplot", "viridis", "RColorBrewer",
  "dplyr", "tidyr", "readr",
  "DT", "scales"
)
new_pkgs <- required_pkgs[!required_pkgs %in% rownames(installed.packages())]
if (length(new_pkgs) > 0) {
  message("Instalando: ", paste(new_pkgs, collapse = ", "))
  install.packages(new_pkgs, repos = "https://cran.rstudio.com/")
}

suppressPackageStartupMessages({
  invisible(lapply(required_pkgs, library, character.only = TRUE))
})

# ── 1. CONFIGURACIÓN ──────────────────────────────────────────────────────────
source("config.R")

# ── 2. MÓDULOS Y HELPERS ──────────────────────────────────────────────────────
source("R/data_prep.R")
source("R/palettes.R")
source("R/ui_helpers.R")
source("R/mod_eda.R")
source("R/mod_autocorr.R")
source("R/mod_kriging.R")
source("R/mod_rf.R")
source("R/mod_priorizacion.R")

# ── 3. DATOS ──────────────────────────────────────────────────────────────────
# IMPORTANTE: evitar nombres que pisen funciones base de R:
#   df  → pisa stats::df (distribución F)
#   dt  → pisa data.table::dt en algunos entornos
# Se usan nombres con prefijo app_ para el entorno global
.datos    <- load_data(cfg)
app_df    <- .datos$df        # era: df
app_df_sf <- .datos$df_sf     # era: df_sf
stats_key <- .datos$stats_key
bbox      <- .datos$bbox
rm(.datos)

# Paletas y tema
pals    <- build_palettes(app_df, cfg)
tema_gg <- build_tema_gg()