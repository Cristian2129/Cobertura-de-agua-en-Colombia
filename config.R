# ══════════════════════════════════════════════════════════════════════════════
#  config.R — Parámetros centralizados de la aplicación
#  ÚNICA responsabilidad: definir la lista `cfg`.
#  NO debe contener source(), library() ni lógica de carga de datos.
# ══════════════════════════════════════════════════════════════════════════════

cfg <- list(
  
  # ── Rutas de datos ─────────────────────────────────────────────────────────
  paths = list(
    gpkg       = "data/data_acueducto_final.gpkg",
    csv        = "data/data_acueducto_final.csv",
    gpkg_layer = "municipios"   # nombre de la capa dentro del .gpkg
  ),
  
  # ── Colores corporativos ────────────────────────────────────────────────────
  colors = list(
    primary   = "#2166ac",
    secondary = "#4dac26",
    danger    = "#d6604d",
    warning   = "#f4a261",
    neutral   = "#888888"
  ),
  
  # ── KPIs del home ───────────────────────────────────────────────────────────
  kpi = list(
    umbral_critico = 40,   # % — municipios en zona crítica
    umbral_bueno   = 80    # % — municipios con buena cobertura
  ),
  
  # ── Mapa centrado en Colombia ───────────────────────────────────────────────
  mapa = list(
    lon  = -74.0,
    lat  =   4.5,
    zoom =    5
  ),
  
  # ── Clasificación IRCA ──────────────────────────────────────────────────────
  irca = list(
    breaks = c(-Inf, 5, 14, 35, 80, Inf),
    labels = c("Sin riesgo", "Bajo", "Medio", "Alto", "Inviable"),
    colores = c("#1a9641", "#a6d96a", "#ffffbf", "#fdae61", "#d7191c")
  ),
  
  # ── Priorización territorial ────────────────────────────────────────────────
  priorizacion = list(
    critico_acueducto = 40,   # % — umbral categoría Crítica
    alto_acueducto    = 60,   # % — umbral categoría Alta
    medio_acueducto   = 80,   # % — umbral categoría Media
    niveles  = c("Crítica", "Alta", "Media", "Normal"),
    colores  = c("#d7191c", "#fdae61", "#ffffbf", "#1a9641")
  ),
  
  # ── Autocorrelación de Moran ────────────────────────────────────────────────
  moran = list(
    k = 5   # número de vecinos KNN
  ),
  
  # ── Kriging ─────────────────────────────────────────────────────────────────
  kriging = list(
    vgm_modelos      = c("Sph", "Exp", "Gau", "Mat"),
    covars_universal = c("altitud", "IPM"),   # covariables para Kriging Universal
    crs_proyectado   = 3116,     # EPSG MAGNA-SIRGAS Colombia — distancias en metros
    grid_res_km      = 30,       # resolución del grid de predicción
    nmax             = 40,       # vecinos máximos en krige()
    bbox_fallback = list(        # bbox hardcodeado Colombia (fallback si falla geometría)
      lon_min = -79.0,
      lon_max = -66.5,
      lat_min =  -4.5,
      lat_max =  12.5
    )
  ),
  
  # ── Random Forest ───────────────────────────────────────────────────────────
  rf = list(
    seed             = 42,
    features         = c("pct_alcantarillado", "pct_energia",
                         "IPM", "IRCA", "altitud"),
    excluir_siempre  = c("MPIO_CNMBR", "DPTO_CNMBR",
                         "IRCA_categoria", "zona_critica"),
    trees_cv_espacial   = 300,   # árboles usados en cada fold del CV espacial
    # Tuning automático
    tune_trees          = 200,   # árboles para el grid search OOB
    tune_mtry_values    = c(1L, 2L, 3L, 4L, 5L),
    tune_nodesize_values = c(3L, 5L, 10L, 20L)
  )
  
)
