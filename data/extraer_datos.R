# ══════════════════════════════════════════════════════════════════════════════
# PROYECTO: Acceso a agua potable y estimación espacial de cobertura
# Fuente: DANE Geoportal + IRCA + IPM + Alcantarillado + Energía + Altitud 2018
# ══════════════════════════════════════════════════════════════════════════════

# ── 0. DEPENDENCIAS ───────────────────────────────────────────────────────────
required_pkgs <- c("httr2", "jsonlite", "dplyr", "sf", "readr", "elevatr")
new_pkgs <- required_pkgs[!required_pkgs %in% rownames(installed.packages())]
if (length(new_pkgs) > 0) install.packages(new_pkgs, repos = "https://cran.rstudio.com/")

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(sf)
  library(readr)
  library(elevatr)
})

# ── FUNCIÓN GENÉRICA PARA APIs DANE ──────────────────────────────────────────
# Descarga una página de 1000 registros con offset dado
get_dane_page <- function(base_url, offset) {
  url <- paste0(base_url, "&resultOffset=", offset, "&resultRecordCount=1000")
  resp <- request(url) |>
    req_timeout(60) |>
    req_perform()
  json <- resp |>
    resp_body_string() |>
    fromJSON(flatten = TRUE)
  json$features
}

# Descarga hasta 2000 registros (suficiente para ~1120 municipios Colombia)
fetch_dane <- function(base_url) {
  p1 <- get_dane_page(base_url, 0)
  p2 <- tryCatch(get_dane_page(base_url, 1000), error = function(e) NULL)
  df <- bind_rows(p1, p2)
  names(df) <- gsub("attributes\\.", "", names(df))
  df
}

# Helper: inspeccionar columnas si hay dudas del nombre exacto
inspect_cols <- function(df, label) {
  cat("\n=== Columnas disponibles en", label, "===\n")
  print(names(df))
}

# ── 1. COBERTURA DE ACUEDUCTO ─────────────────────────────────────────────────
cat(">> Descargando acueducto...\n")
df_acueducto_raw <- fetch_dane(paste0(
  "https://geoportal.dane.gov.co/mparcgis/rest/services/INDICADORES_VIVIENDA/",
  "Serv_Mpios_CoberturaAcueducto_Ano_2018/MapServer/1/query",
  "?where=1%3D1&outFields=*&returnGeometry=false&f=pjson"
))
inspect_cols(df_acueducto_raw, "acueducto")

df_acueducto <- df_acueducto_raw |>
  mutate(
    MPIO_CCDGO    = as.character(MPIO_CCDGO),
    CL0_AC_TU1    = as.numeric(CL0_AC_TU1),
    CL0_AC_TU2    = as.numeric(CL0_AC_TU2),
    pct_acueducto = CL0_AC_TU1 / (CL0_AC_TU1 + CL0_AC_TU2) * 100
  ) |>
  mutate(pct_acueducto = pmax(0, pmin(100, pct_acueducto))) |>
  select(MPIO_CCDGO, pct_acueducto, CL0_AC_TU1, CL0_AC_TU2)

cat("  Municipios acueducto:", nrow(df_acueducto), "\n")

# ── 2. COBERTURA DE ALCANTARILLADO ────────────────────────────────────────────
cat(">> Descargando alcantarillado...\n")
df_alc_raw <- fetch_dane(paste0(
  "https://geoportal.dane.gov.co/mparcgis/rest/services/INDICADORES_VIVIENDA/",
  "Serv_Mpios_CoberturaAlcantarillado_Ano_2018/MapServer/5/query",
  "?where=1%3D1&outFields=*&returnGeometry=false&f=json"
))
inspect_cols(df_alc_raw, "alcantarillado")

df_alcantarillado <- df_alc_raw |>
  mutate(
    MPIO_CCDGO         = as.character(MPIO_CCDGO),
    pct_alcantarillado = pmax(0, pmin(100, as.numeric(CL0_AL_PP1)))
  ) |>
  select(MPIO_CCDGO, pct_alcantarillado)

cat("  Municipios alcantarillado:", nrow(df_alcantarillado), "\n")

# ── 3. COBERTURA DE ENERGÍA ───────────────────────────────────────────────────
cat(">> Descargando energía...\n")
df_ene_raw <- fetch_dane(paste0(
  "https://portalgis.dane.gov.co/mparcgis/rest/services/INDICADORES_VIVIENDA/",
  "Serv_Mpios_CoberturaEnergia_Ano_2018/MapServer/5/query",
  "?where=1%3D1&outFields=*&returnGeometry=false&f=pjson"
))
inspect_cols(df_ene_raw, "energía")

df_energia <- df_ene_raw |>
  mutate(
    MPIO_CCDGO  = as.character(MPIO_CCDGO),
    pct_energia = pmax(0, pmin(100, as.numeric(CL0_EE_PP1)))
  ) |>
  select(MPIO_CCDGO, pct_energia)

cat("  Municipios energía:", nrow(df_energia), "\n")

# ── 4. IPM ────────────────────────────────────────────────────────────────────
cat(">> Descargando IPM...\n")
df_ipm_raw <- fetch_dane(paste0(
  "https://portalgis.dane.gov.co/mparcgis/rest/services/INDICADORES_COND_DE_VIDA/",
  "Serv_Mpios_IndPobrezaMultidimensional_2018/MapServer/4/query",
  "?where=1%3D1&outFields=*&returnGeometry=false&f=json"
))
inspect_cols(df_ipm_raw, "IPM")

ipm_col <- names(df_ipm_raw)[grepl("^IPM", names(df_ipm_raw), ignore.case = TRUE)][1]
if (is.na(ipm_col)) stop("No se encontró columna IPM. Revisa inspect_cols arriba.")
cat("  Columna IPM detectada:", ipm_col, "\n")

df_ipm <- df_ipm_raw |>
  mutate(
    MPIO_CCDGO = as.character(MPIO_CCDGO),
    IPM        = as.numeric(.data[[ipm_col]])
  ) |>
  select(MPIO_CCDGO, IPM)

cat("  Municipios IPM:", nrow(df_ipm), "\n")

# ── 5. IRCA ───────────────────────────────────────────────────────────────────
cat(">> Cargando IRCA desde CSV local...\n")
irca_path <- "Calidad_del_Agua_para_Consumo_Humano_en_Colombia_20260506.csv"
if (!file.exists(irca_path)) stop("Archivo IRCA no encontrado: ", irca_path)

df_irca <- read_csv(irca_path, show_col_types = FALSE) |>
  mutate(
    MunicipioCodigo = as.character(MunicipioCodigo),
    IRCA            = as.numeric(IRCA),
    IRCAurbano      = suppressWarnings(as.numeric(IRCAurbano)),
    IRCArural       = suppressWarnings(as.numeric(IRCArural))
  ) |>
  select(
    MPIO_CCDGO   = MunicipioCodigo,
    IRCA,
    IRCAurbano,
    IRCArural,
    nivel_riesgo = `Nivel de riesgo`
  )

cat("  Municipios IRCA:", nrow(df_irca), "\n")

# ── 6. SHAPEFILE → DISSOLVE → CENTROIDES ─────────────────────────────────────
cat(">> Procesando shapefile municipal...\n")
shp_path <- "MGN_MPIO_POLITICO.shp"
if (!file.exists(shp_path)) stop("Shapefile no encontrado: ", shp_path)

mpio <- st_read(shp_path, quiet = TRUE) |>
  group_by(MPIO_CCNCT, MPIO_CNMBR, DPTO_CCDGO, DPTO_CNMBR) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  st_transform(4326) |>
  mutate(
    lon = st_coordinates(st_centroid(geometry))[, 1],
    lat = st_coordinates(st_centroid(geometry))[, 2]
  )

cat("  Municipios en shapefile:", nrow(mpio), "\n")

# ── 7. ALTITUD DESDE CENTROIDES ───────────────────────────────────────────────
cat(">> Obteniendo altitud (elevatr AWS)... esto puede tardar ~2 min\n")
pts <- mpio |>
  st_drop_geometry() |>
  select(lon, lat) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

mpio$altitud <- get_elev_point(pts, src = "aws")$elevation
cat("  Altitud OK. NAs:", sum(is.na(mpio$altitud)), "\n")

# ── 8. JOIN FINAL ─────────────────────────────────────────────────────────────
cat(">> Construyendo dataset final...\n")

# Normalizar códigos municipales a 5 dígitos con zero-padding
pad5 <- function(x) formatC(as.integer(x), width = 5, flag = "0")

mpio              <- mpio              |> mutate(MPIO_CCNCT = pad5(MPIO_CCNCT))
df_acueducto      <- df_acueducto      |> mutate(MPIO_CCDGO = pad5(MPIO_CCDGO))
df_alcantarillado <- df_alcantarillado |> mutate(MPIO_CCDGO = pad5(MPIO_CCDGO))
df_energia        <- df_energia        |> mutate(MPIO_CCDGO = pad5(MPIO_CCDGO))
df_ipm            <- df_ipm            |> mutate(MPIO_CCDGO = pad5(MPIO_CCDGO))
df_irca           <- df_irca           |> mutate(MPIO_CCDGO = pad5(MPIO_CCDGO))

data_final <- mpio |>
  left_join(df_acueducto,      by = c("MPIO_CCNCT" = "MPIO_CCDGO")) |>
  left_join(df_alcantarillado, by = c("MPIO_CCNCT" = "MPIO_CCDGO")) |>
  left_join(df_energia,        by = c("MPIO_CCNCT" = "MPIO_CCDGO")) |>
  left_join(df_ipm,            by = c("MPIO_CCNCT" = "MPIO_CCDGO")) |>
  left_join(df_irca,           by = c("MPIO_CCNCT" = "MPIO_CCDGO"))

cat("  Municipios después del join:", nrow(data_final), "\n")

# ── 9. TRATAMIENTO DE NA ──────────────────────────────────────────────────────
data_final <- data_final |>
  filter(!is.na(pct_acueducto))

cat("  Municipios con pct_acueducto:", nrow(data_final), "\n")

data_final <- data_final |>
  mutate(
    IPM_imputado  = is.na(IPM),
    IRCA_imputado = is.na(IRCA)
  )

# Paso 1: mediana departamental
data_final <- data_final |>
  group_by(DPTO_CCDGO) |>
  mutate(
    IPM  = ifelse(is.na(IPM),  median(IPM,  na.rm = TRUE), IPM),
    IRCA = ifelse(is.na(IRCA), median(IRCA, na.rm = TRUE), IRCA)
  ) |>
  ungroup()

# Paso 2: fallback nacional
data_final <- data_final |>
  mutate(
    IPM_imputado_global  = is.na(IPM),
    IRCA_imputado_global = is.na(IRCA),
    IPM  = ifelse(is.na(IPM),  median(IPM,  na.rm = TRUE), IPM),
    IRCA = ifelse(is.na(IRCA), median(IRCA, na.rm = TRUE), IRCA)
  )

cat("\n=== Reporte de imputación ===\n")
cat("IPM  imputado departamental:", sum(data_final$IPM_imputado  & !data_final$IPM_imputado_global),  "\n")
cat("IPM  imputado nacional:     ", sum(data_final$IPM_imputado_global),  "\n")
cat("IRCA imputado departamental:", sum(data_final$IRCA_imputado & !data_final$IRCA_imputado_global), "\n")
cat("IRCA imputado nacional:     ", sum(data_final$IRCA_imputado_global), "\n")
cat("IRCAurbano con NA:          ", sum(is.na(data_final$IRCAurbano)), "\n")
cat("IRCArural  con NA:          ", sum(is.na(data_final$IRCArural)),  "\n")

# ── 10. VERIFICACIÓN FINAL ────────────────────────────────────────────────────
cat("\n=== NAs por columna ===\n")
data_final |>
  st_drop_geometry() |>
  summarise(across(everything(), ~ sum(is.na(.)))) |>
  print(width = Inf)

cat("\nMunicipios finales:", nrow(data_final), "\n")
cat("Municipios sin acueducto (NA):", sum(is.na(data_final$pct_acueducto)), "\n")
cat("Municipios sin IPM (tras imputar):", sum(is.na(data_final$IPM)), "\n")

# ── 11. GUARDAR ───────────────────────────────────────────────────────────────
cat("\n>> Guardando archivos en data/...\n")
if (!dir.exists("data")) dir.create("data")

# A) GeoPackage — conserva geometría real, para Kriging / Moran / mapas sf
#    Nombre de capa alineado con config.R → cfg$paths$gpkg_layer
st_write(data_final, "data/data_acueducto_final.gpkg",
         layer = "data_acueducto_final", delete_layer = TRUE, quiet = TRUE)
cat("  Guardado: data/data_acueducto_final.gpkg  (capa: data_acueducto_final)\n")

# B) CSV plano — para EDA y Random Forest
data_csv <- data_final |>
  mutate(geometry_wkt = st_as_text(geometry)) |>
  st_drop_geometry()

write_csv(data_csv, "data/data_acueducto_final.csv")
cat("  Guardado: data/data_acueducto_final.csv\n")

cat("\nExtraccion completa.\n")
cat("  Filas exportadas:", nrow(data_final), "\n")
cat("  Columnas CSV:    ", ncol(data_csv),   "\n")
cat("  Columnas GPKG:   ", ncol(data_final), "\n")