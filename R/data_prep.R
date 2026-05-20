# ══════════════════════════════════════════════════════════════════════════════
#  R/data_prep.R — Carga, validación y preparación de datos
#  Produce dos objetos globales:
#    df    — tibble plano para EDA y RF
#    df_sf — sf con geometría real para Kriging y Moran
#  Y un objeto de estadísticas resumen:
#    stats_key — lista de KPIs para el home
# ══════════════════════════════════════════════════════════════════════════════

load_data <- function(cfg) {
  
  # ── 1. VERIFICAR ARCHIVOS ──────────────────────────────────────────────────
  if (!file.exists(cfg$paths$gpkg))
    stop("No se encontró el GeoPackage: ", cfg$paths$gpkg,
         "\nCopia data_acueducto_final.gpkg en la carpeta data/")
  
  if (!file.exists(cfg$paths$csv))
    stop("No se encontró el CSV: ", cfg$paths$csv,
         "\nCopia data_acueducto_final.csv en la carpeta data/")
  
  # ── 2. CARGA ESPACIAL (Kriging / Moran) ────────────────────────────────────
  df_sf_raw <- sf::st_read(
    cfg$paths$gpkg,
    layer = cfg$paths$gpkg_layer,
    quiet = TRUE
  )
  message("  Capas disponibles : ",
          paste(sf::st_layers(cfg$paths$gpkg)$name, collapse = ", "))
  message("  Columnas gpkg     : ",
          paste(names(df_sf_raw), collapse = ", "))
  message("  Clase geometría   : ",
          class(sf::st_geometry(df_sf_raw))[1])
  
  df_sf <- df_sf_raw |>
    sf::st_transform(4326) |>
    dplyr::mutate(
      pct_acueducto      = as.numeric(pct_acueducto),
      pct_alcantarillado = as.numeric(pct_alcantarillado),
      pct_energia        = as.numeric(pct_energia),
      IPM                = as.numeric(IPM),
      IRCA               = as.numeric(IRCA),
      altitud            = as.numeric(altitud),
      lon                = as.numeric(lon),
      lat                = as.numeric(lat)
    ) |>
    # Sanidad de rangos
    dplyr::mutate(
      pct_acueducto      = pmax(0, pmin(100, pct_acueducto)),
      pct_alcantarillado = pmax(0, pmin(100, pct_alcantarillado)),
      pct_energia        = pmax(0, pmin(100, pct_energia))
    ) |>
    # Categorías derivadas
    dplyr::mutate(
      IRCA_categoria = cut(
        IRCA,
        breaks = cfg$irca$breaks,
        labels = cfg$irca$labels,
        right  = TRUE
      ),
      zona_critica = pct_acueducto < cfg$kpi$umbral_critico
    ) |>
    dplyr::filter(!is.na(pct_acueducto), !is.na(lon), !is.na(lat))
  
  # ── 3. CARGA PLANA (EDA / RF) ──────────────────────────────────────────────
  df <- readr::read_csv(cfg$paths$csv, show_col_types = FALSE) |>
    dplyr::mutate(
      pct_acueducto      = as.numeric(pct_acueducto),
      pct_alcantarillado = as.numeric(pct_alcantarillado),
      pct_energia        = as.numeric(pct_energia),
      IPM                = as.numeric(IPM),
      IRCA               = as.numeric(IRCA),
      altitud            = as.numeric(altitud),
      lon                = as.numeric(lon),
      lat                = as.numeric(lat)
    ) |>
    dplyr::mutate(
      pct_acueducto      = pmax(0, pmin(100, pct_acueducto)),
      pct_alcantarillado = pmax(0, pmin(100, pct_alcantarillado)),
      pct_energia        = pmax(0, pmin(100, pct_energia)),
      IRCA_categoria = cut(
        IRCA,
        breaks = cfg$irca$breaks,
        labels = cfg$irca$labels,
        right  = TRUE
      ),
      zona_critica = pct_acueducto < cfg$kpi$umbral_critico
    ) |>
    dplyr::filter(!is.na(pct_acueducto), !is.na(lon), !is.na(lat))
  
  # ── 4. MEDIANAS DE REFERENCIA (para priorización) ──────────────────────────
  # Se calculan una sola vez aquí y viajan con los datos
  df <- df |>
    dplyr::mutate(
      med_ipm_ref  = median(IPM,  na.rm = TRUE),
      med_irca_ref = median(IRCA, na.rm = TRUE)
    )
  
  df_sf <- df_sf |>
    dplyr::mutate(
      med_ipm_ref  = median(IPM,  na.rm = TRUE),
      med_irca_ref = median(IRCA, na.rm = TRUE)
    )
  
  # ── 5. BBOX DESDE DATOS REALES (para grid de Kriging) ─────────────────────
  # sf::st_geometry() es agnóstico al nombre de la columna ("geometry", "geom", etc.)
  bbox_real <- tryCatch({
    geom <- sf::st_geometry(df_sf)
    if (is.null(geom) || length(geom) == 0)
      stop("geometría vacía")
    coords <- sf::st_coordinates(sf::st_centroid(geom))
    list(
      lon_min = floor(min(coords[, 1]) * 2) / 2,
      lon_max = ceiling(max(coords[, 1]) * 2) / 2,
      lat_min = floor(min(coords[, 2]) * 2) / 2,
      lat_max = ceiling(max(coords[, 2]) * 2) / 2
    )
  }, error = function(e) {
    # Fallback 1: usar columnas lon/lat del propio df_sf si existen
    if (all(c("lon", "lat") %in% names(df_sf))) {
      message("  ⚠ Geometría no válida — bbox desde columnas lon/lat del gpkg.")
      list(
        lon_min = floor(min(df_sf$lon, na.rm = TRUE) * 2) / 2,
        lon_max = ceiling(max(df_sf$lon, na.rm = TRUE) * 2) / 2,
        lat_min = floor(min(df_sf$lat, na.rm = TRUE) * 2) / 2,
        lat_max = ceiling(max(df_sf$lat, na.rm = TRUE) * 2) / 2
      )
    } else if (all(c("lon", "lat") %in% names(df))) {
      # Fallback 2: columnas lon/lat del CSV
      message("  ⚠ Geometría no válida — bbox desde columnas lon/lat del CSV.")
      list(
        lon_min = floor(min(df$lon, na.rm = TRUE) * 2) / 2,
        lon_max = ceiling(max(df$lon, na.rm = TRUE) * 2) / 2,
        lat_min = floor(min(df$lat, na.rm = TRUE) * 2) / 2,
        lat_max = ceiling(max(df$lat, na.rm = TRUE) * 2) / 2
      )
    } else {
      # Fallback 3: bbox hardcodeado Colombia completa desde config
      message("  ⚠ Usando bbox_fallback de config.R.")
      cfg$kriging$bbox_fallback
    }
  })
  
  # ── 6. ESTADÍSTICAS RESUMEN (KPIs del home) ─────────────────────────────────
  stats_key <- list(
    n_mpios  = nrow(df),
    n_deptos = dplyr::n_distinct(df$DPTO_CNMBR),
    media    = round(mean(df$pct_acueducto, na.rm = TRUE), 1),
    mediana  = round(median(df$pct_acueducto, na.rm = TRUE), 1),
    min_cob  = round(min(df$pct_acueducto, na.rm = TRUE), 1),
    max_cob  = round(max(df$pct_acueducto, na.rm = TRUE), 1),
    criticos = sum(df$pct_acueducto < cfg$kpi$umbral_critico, na.rm = TRUE),
    buenos   = sum(df$pct_acueducto > cfg$kpi$umbral_bueno,   na.rm = TRUE)
  )
  
  # ── 7. REPORTE DE CARGA ────────────────────────────────────────────────────
  message("── data_prep OK ──────────────────────────────")
  message("  Municipios cargados : ", stats_key$n_mpios)
  message("  Departamentos       : ", stats_key$n_deptos)
  message("  Cobertura media     : ", stats_key$media, "%")
  message("  Municipios críticos : ", stats_key$criticos,
          " (< ", cfg$kpi$umbral_critico, "%)")
  message("  BBox real           : lon [",
          bbox_real$lon_min, ", ", bbox_real$lon_max, "] | lat [",
          bbox_real$lat_min, ", ", bbox_real$lat_max, "]")
  message("──────────────────────────────────────────────")
  
  list(
    df        = df,
    df_sf     = df_sf,
    stats_key = stats_key,
    bbox      = bbox_real
  )
}