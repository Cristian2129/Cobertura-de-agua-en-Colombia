# ══════════════════════════════════════════════════════════════════════════════
#  R/palettes.R — Paletas Leaflet, escalas ggplot y tema visual
# ══════════════════════════════════════════════════════════════════════════════

build_palettes <- function(df, cfg) {
  list(
    # Cobertura 0–100 %
    cob = leaflet::colorNumeric(
      palette = rev(RColorBrewer::brewer.pal(11, "RdYlBu")),
      domain  = c(0, 100)
    ),
    # IPM (dominio dinámico desde los datos)
    ipm = leaflet::colorNumeric(
      palette = RColorBrewer::brewer.pal(9, "YlOrRd"),
      domain  = range(df$IPM, na.rm = TRUE)
    ),
    # IRCA por categoría
    irca_cat = leaflet::colorFactor(
      palette  = cfg$irca$colores,
      domain   = cfg$irca$labels,
      na.color = cfg$colors$neutral
    ),
    # Priorización
    prio = leaflet::colorFactor(
      palette = cfg$priorizacion$colores,
      levels  = cfg$priorizacion$niveles
    ),
    # Escala ggplot2 continua (para gráficos internos)
    gg_fill_div = ggplot2::scale_fill_gradient2(
      low      = "#d6604d",
      mid      = "white",
      high     = "#2166ac",
      midpoint = 50
    )
  )
}

build_tema_gg <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(
        face = "bold", hjust = 0.5, size = 14, color = "#1a2e4a"
      ),
      plot.subtitle = ggplot2::element_text(
        hjust = 0.5, color = "grey40", size = 11
      ),
      legend.position  = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}
