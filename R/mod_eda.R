# ══════════════════════════════════════════════════════════════════════════════
#  R/mod_eda.R — Módulo: Análisis Exploratorio de Datos Espacial
#  Expone: mod_eda_ui(id) / mod_eda_server(id, df, df_sf, pals, tema_gg, stats_key, cfg)
# ══════════════════════════════════════════════════════════════════════════════

mod_eda_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      br(),
      page_title(
        "Análisis Exploratorio de Datos Espaciales",
        "Distribución de la variable objetivo, covariables y sus relaciones."
      ),
      tags$hr(class = "divider"),
      
      # ── Sección 1: Distribución + boxplot departamental ──────────────────
      section_header("1", "Distribución y cobertura por departamento",
                     "Histograma de la variable objetivo y comparación departamental"),
      fluidRow(
        column(6,
               tags$h5("Distribución de cobertura de acueducto municipal",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_hist"), height = "480px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Cobertura mediana por departamento",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_boxdep"), height = "480px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 2: Mapa + correlación ────────────────────────────────────
      section_header("2", "Distribución espacial y correlaciones",
                     "Mapa de cobertura municipal y matriz de correlación entre variables"),
      fluidRow(
        column(7,
               tags$h5("Mapa de cobertura de acueducto",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_cob"), height = "460px"),
                 color = "#2166ac"
               )
        ),
        column(5,
               tags$h5("Matriz de correlación",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotOutput(ns("plot_corr"), height = "460px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 3: Scatter IPM vs Acueducto ──────────────────────────────
      section_header("3", "Relación cobertura vs pobreza",
                     "Dispersión entre acueducto e IPM coloreada por departamento"),
      fluidRow(
        column(12,
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_scatter"), height = "420px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 4: Tabla resumen ──────────────────────────────────────────
      section_header("4", "Tabla de datos",
                     "Exploración interactiva del dataset completo"),
      fluidRow(
        column(12,
               shinycssloaders::withSpinner(
                 DT::dataTableOutput(ns("tabla_resumen")),
                 color = "#2166ac"
               )
        )
      ),
      br()
    )
  )
}

mod_eda_server <- function(id, df, df_sf, pals, tema_gg, stats_key, cfg) {
  moduleServer(id, function(input, output, session) {
    
    # ── Histograma ────────────────────────────────────────────────────────
    output$plot_hist <- plotly::renderPlotly({
      p <- ggplot2::ggplot(df, ggplot2::aes(x = pct_acueducto)) +
        ggplot2::geom_histogram(
          bins = 30, fill = cfg$colors$primary,
          color = "white", alpha = 0.85
        ) +
        ggplot2::geom_vline(
          xintercept = stats_key$media,
          color = cfg$colors$danger, linetype = "dashed", linewidth = 0.9
        ) +
        ggplot2::annotate("text",
                          x = stats_key$media + 2, y = Inf, vjust = 2,
                          label = paste0("Media: ", stats_key$media, "%"),
                          color = cfg$colors$danger, size = 3.5, hjust = 0
        ) +
        ggplot2::labs(
          x = "Cobertura de acueducto (%)", y = "Municipios",
          title = "Distribución de cobertura municipal"
        ) +
        tema_gg
      plotly::ggplotly(p) |> plotly::layout(showlegend = FALSE)
    })
    
    # ── Boxplot por departamento ──────────────────────────────────────────
    output$plot_boxdep <- plotly::renderPlotly({
      dep_order <- df |>
        dplyr::group_by(DPTO_CNMBR) |>
        dplyr::summarise(med = median(pct_acueducto, na.rm = TRUE)) |>
        dplyr::arrange(med) |>
        dplyr::pull(DPTO_CNMBR)
      
      df_box <- df |>
        dplyr::mutate(DPTO_CNMBR = factor(DPTO_CNMBR, levels = dep_order))
      
      plotly::plot_ly(
        df_box,
        x         = ~pct_acueducto,
        y         = ~DPTO_CNMBR,
        type      = "box",
        orientation = "h",
        marker    = list(color = cfg$colors$primary, opacity = 0.7),
        line      = list(color = "#444"),
        hovertemplate = "<b>%{y}</b><br>Mediana: %{median:.1f}%<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = "Cobertura (%)", range = c(0, 100)),
          yaxis = list(title = "", tickfont = list(size = 9)),
          showlegend = FALSE
        )
    })
    
    # ── Mapa de cobertura ─────────────────────────────────────────────────
    output$mapa_cob <- leaflet::renderLeaflet({
      # Extraer centroides para que leaflet funcione con polígonos o puntos
      df_pts <- df_sf |>
        dplyr::mutate(
          geom_centroid = sf::st_centroid(sf::st_geometry(df_sf)),
          lon_c = sf::st_coordinates(geom_centroid)[, 1],
          lat_c = sf::st_coordinates(geom_centroid)[, 2]
        ) |>
        sf::st_drop_geometry()
      
      leaflet::leaflet(df_pts) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon_c, lat = ~lat_c,
          radius      = 5,
          color       = "white", weight = 0.5,
          fillColor   = ~pals$cob(pct_acueducto),
          fillOpacity = 0.85,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Depto: ", DPTO_CNMBR, "<br>",
            "Cobertura: <b>", round(pct_acueducto, 1), "%</b><br>",
            "IPM: ", round(IPM, 1), " | IRCA: ", round(IRCA, 1)
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pals$cob, values = ~pct_acueducto,
          title = "% Cobertura", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
    # ── Matriz de correlación ─────────────────────────────────────────────
    output$plot_corr <- renderPlot({
      vars_sel <- df |>
        dplyr::select(
          pct_acueducto, pct_alcantarillado, pct_energia,
          IPM, IRCA, altitud
        ) |>
        dplyr::rename(
          Acueducto = pct_acueducto, Alcantarillado = pct_alcantarillado,
          Energía   = pct_energia,   IPM = IPM,
          IRCA      = IRCA,          Altitud = altitud
        )
      mat_cor <- cor(vars_sel, use = "complete.obs")
      corrplot::corrplot(
        mat_cor, method = "color", type = "upper",
        addCoef.col = "black", number.cex = 0.75,
        tl.col = "black", tl.srt = 45, tl.cex = 0.95,
        col = grDevices::colorRampPalette(
          c(cfg$colors$danger, "white", cfg$colors$primary)
        )(200),
        title = "Correlación entre variables", mar = c(0, 0, 2, 0)
      )
    })
    
    # ── Scatter IPM vs Acueducto ──────────────────────────────────────────
    output$plot_scatter <- plotly::renderPlotly({
      p <- ggplot2::ggplot(
        df,
        ggplot2::aes(
          x = IPM, y = pct_acueducto,
          color = DPTO_CNMBR, text = MPIO_CNMBR
        )
      ) +
        ggplot2::geom_point(alpha = 0.6, size = 2) +
        ggplot2::geom_smooth(
          ggplot2::aes(group = 1),
          method = "loess", se = TRUE,
          color = cfg$colors$secondary, fill = "grey80", linewidth = 1
        ) +
        ggplot2::labs(
          x = "IPM (Índice de Pobreza Multidimensional)",
          y = "Cobertura de acueducto (%)",
          title = "Cobertura de acueducto vs pobreza multidimensional"
        ) +
        tema_gg +
        ggplot2::theme(legend.position = "none")
      plotly::ggplotly(p, tooltip = c("text", "x", "y")) |>
        plotly::layout(showlegend = FALSE)
    })
    
    # ── Tabla resumen ─────────────────────────────────────────────────────
    output$tabla_resumen <- DT::renderDataTable({
      resumen <- df |>
        dplyr::select(
          DPTO_CNMBR, MPIO_CNMBR, pct_acueducto, pct_alcantarillado,
          pct_energia, IPM, IRCA, altitud
        ) |>
        dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 2))) |>
        dplyr::rename(
          Departamento        = DPTO_CNMBR,
          Municipio           = MPIO_CNMBR,
          `Acueducto (%)`     = pct_acueducto,
          `Alcantarillado (%)` = pct_alcantarillado,
          `Energía (%)`       = pct_energia,
          `Altitud (m)`       = altitud
        )
      DT::datatable(
        resumen,
        filter  = "top",
        options = list(
          pageLength = 10, scrollX = TRUE,
          language = list(
            url = "//cdn.datatables.net/plug-ins/1.13.1/i18n/es-ES.json"
          )
        ),
        rownames = FALSE
      ) |>
        DT::formatStyle(
          "Acueducto (%)",
          background         = DT::styleColorBar(c(0, 100), "#74add1"),
          backgroundSize     = "98% 60%",
          backgroundRepeat   = "no-repeat",
          backgroundPosition = "center"
        )
    })
  })
}