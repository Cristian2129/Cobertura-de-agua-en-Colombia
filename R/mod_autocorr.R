# ══════════════════════════════════════════════════════════════════════════════
#  R/mod_autocorr.R — Módulo: Autocorrelación Espacial (Moran's I + LISA)
#  Expone: mod_autocorr_ui(id) / mod_autocorr_server(id, df, pals, tema_gg, cfg)
# ══════════════════════════════════════════════════════════════════════════════

mod_autocorr_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      br(),
      page_title(
        "Autocorrelación Espacial",
        "Test global de Moran's I, diagrama de dispersión de Moran y clusters LISA."
      ),
      tags$hr(class = "divider"),
      
      # ── Sección 1: Estadístico de Moran + diagrama ────────────────────────
      section_header("1", "Test global de Moran's I",
                     paste0("Matriz de vecinos KNN — k configurable desde config.R")),
      fluidRow(
        column(4,
               tags$h5("Resultado del test",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 uiOutput(ns("moran_ui")), color = "#2166ac"
               )
        ),
        column(8,
               tags$h5("Diagrama de dispersión de Moran",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_moran"), height = "400px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 2: LISA ───────────────────────────────────────────────────
      section_header("2", "Clusters LISA (Local Moran's I)",
                     "Clasificación de municipios: HH, LL, HL, LH — p < 0.05"),
      fluidRow(
        column(6,
               tags$h5("Mapa de clusters LISA",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_lisa"), height = "460px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Distribución de clusters",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_lisa_bar"), height = "460px"),
                 color = "#2166ac"
               )
        )
      ),
      br()
    )
  )
}

mod_autocorr_server <- function(id, df, df_sf, pals, tema_gg, cfg) {
  moduleServer(id, function(input, output, session) {
    
    # ── Reactive: cálculo de Moran (pesado, se cachea) ────────────────────
    moran_data <- reactive({
      withProgress(message = "Calculando autocorrelación espacial...", {
        coords_mat <- cbind(df$lon, df$lat)
        knn_nb     <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = cfg$moran$k))
        pesos      <- spdep::nb2listw(knn_nb, style = "W", zero.policy = TRUE)
        mtest      <- spdep::moran.test(df$pct_acueducto, pesos, zero.policy = TRUE)
        lm_res     <- spdep::localmoran(df$pct_acueducto, pesos, zero.policy = TRUE)
        
        # Variable rezagada para el diagrama de Moran
        lag_y <- spdep::lag.listw(pesos, df$pct_acueducto, zero.policy = TRUE)
        
        list(
          pesos  = pesos,
          mtest  = mtest,
          lm_res = lm_res,
          lag_y  = lag_y
        )
      })
    })
    
    # ── Tarjeta del estadístico de Moran ──────────────────────────────────
    output$moran_ui <- renderUI({
      md      <- moran_data()
      I_val   <- round(md$mtest$estimate["Moran I statistic"], 4)
      z_val   <- round(md$mtest$statistic, 3)
      p_val   <- md$mtest$p.value
      p_txt   <- if (p_val < 0.001) "< 0.001" else round(p_val, 4)
      positivo <- md$mtest$estimate[1] > 0 && p_val < 0.05
      
      bg_veredicto <- if (positivo) "#d4f0dc" else "#fff3cd"
      col_veredicto <- if (positivo) "#1a6e35" else "#856404"
      txt_veredicto <- if (positivo) "✓ Autocorrelación positiva significativa" else
        "⚠ Sin autocorrelación significativa"
      
      tags$div(
        style = "background:linear-gradient(135deg,#f0f7ff,#e0ecff);
                 border:2px solid #2166ac; border-radius:18px;
                 padding:28px 24px; text-align:center;
                 box-shadow:0 6px 20px rgba(33,102,172,0.15);",
        tags$div(
          style = "font-family:'Inter',sans-serif;font-size:0.78em;
                   font-weight:600;color:#2166ac;letter-spacing:0.08em;
                   text-transform:uppercase;margin-bottom:6px;",
          "Estadístico de Moran"
        ),
        tags$div(
          style = "font-family:'Poppins',sans-serif;font-weight:800;
                   font-size:3em;color:#2166ac;line-height:1;margin-bottom:4px;",
          paste0("I = ", I_val)
        ),
        tags$div(
          style = "font-family:'Inter',sans-serif;font-size:0.9em;
                   color:#555;margin-bottom:20px;",
          paste0("z = ", z_val, "  |  p ", p_txt)
        ),
        tags$hr(style = "border:none;border-top:1px solid #c0d8f0;margin:0 0 18px 0;"),
        tags$div(
          style = paste0("background:", bg_veredicto, ";border-radius:10px;
                          padding:12px 16px;"),
          tags$div(
            style = paste0("font-family:'Poppins',sans-serif;font-weight:700;
                            font-size:0.95em;color:", col_veredicto, ";
                            margin-bottom:8px;"),
            txt_veredicto
          ),
          tags$ul(
            style = "text-align:left;font-family:'Inter',sans-serif;
                     font-size:0.82em;color:#333;line-height:1.5;
                     padding-left:16px;margin:0;",
            tags$li("Municipios contiguos tienden a coberturas similares."),
            tags$li(paste0("KNN con k = ", cfg$moran$k, " vecinos.")),
            tags$li("Esto valida el Kriging y justifica lon/lat en el RF.")
          )
        )
      )
    })
    
    # ── Diagrama de dispersión de Moran ───────────────────────────────────
    output$plot_moran <- plotly::renderPlotly({
      md  <- moran_data()
      y_z <- scale(df$pct_acueducto)[, 1]
      l_z <- scale(md$lag_y)[, 1]
      
      df_moran <- data.frame(
        y_z   = y_z,
        lag_z = l_z,
        mpio  = df$MPIO_CNMBR,
        depto = df$DPTO_CNMBR,
        cuadrante = dplyr::case_when(
          y_z >= 0 & l_z >= 0 ~ "HH (alto-alto)",
          y_z <  0 & l_z <  0 ~ "LL (bajo-bajo)",
          y_z >= 0 & l_z <  0 ~ "HL (alto-bajo)",
          TRUE                 ~ "LH (bajo-alto)"
        )
      )
      
      pal_cuad <- c(
        "HH (alto-alto)" = "#2166ac",
        "LL (bajo-bajo)" = "#d6604d",
        "HL (alto-bajo)" = "#74add1",
        "LH (bajo-alto)" = "#f4a261"
      )
      
      p <- ggplot2::ggplot(
        df_moran,
        ggplot2::aes(x = y_z, y = lag_z, color = cuadrante, text = mpio)
      ) +
        ggplot2::geom_point(alpha = 0.6, size = 2) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
        ggplot2::geom_smooth(
          ggplot2::aes(group = 1),
          method = "lm", se = FALSE,
          color = "#1a2e4a", linewidth = 1
        ) +
        ggplot2::scale_color_manual(values = pal_cuad) +
        ggplot2::labs(
          x     = "Acueducto estandarizado (z)",
          y     = "Rezago espacial estandarizado (z)",
          title = "Diagrama de dispersión de Moran",
          color = "Cuadrante"
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = c("text", "x", "y"))
    })
    
    # ── Mapa LISA ─────────────────────────────────────────────────────────
    output$mapa_lisa <- leaflet::renderLeaflet({
      md  <- moran_data()
      z_y <- scale(df$pct_acueducto)[, 1]
      z_l <- scale(md$lag_y)[, 1]
      p_local <- md$lm_res[, "Pr(z != E(Ii))"]
      
      cluster <- dplyr::case_when(
        z_y >= 0 & z_l >= 0 & p_local < 0.05 ~ "HH",
        z_y <  0 & z_l <  0 & p_local < 0.05 ~ "LL",
        z_y >= 0 & z_l <  0 & p_local < 0.05 ~ "HL",
        z_y <  0 & z_l >= 0 & p_local < 0.05 ~ "LH",
        TRUE                                   ~ "No significativo"
      )
      
      # Extraer centroides — funciona con MULTIPOLYGON y POINT
      df_lisa_pts <- df_sf |>
        dplyr::mutate(cluster = cluster) |>
        dplyr::mutate(
          geom_c = sf::st_centroid(sf::st_geometry(df_sf)),
          lon_c  = sf::st_coordinates(geom_c)[, 1],
          lat_c  = sf::st_coordinates(geom_c)[, 2]
        ) |>
        sf::st_drop_geometry()
      
      pal_lisa <- leaflet::colorFactor(
        palette = c("#2166ac", "#d6604d", "#74add1", "#f4a261", "grey80"),
        levels  = c("HH", "LL", "HL", "LH", "No significativo")
      )
      
      leaflet::leaflet(df_lisa_pts) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon_c, lat = ~lat_c,
          radius      = 5, color = "white", weight = 0.5,
          fillColor   = ~pal_lisa(cluster), fillOpacity = 0.85,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Cluster LISA: <b>", cluster, "</b><br>",
            "Cobertura: ", round(pct_acueducto, 1), "%"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_lisa,
          values = ~cluster, title = "Cluster LISA", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
    # ── Barras de distribución de clusters ───────────────────────────────
    output$plot_lisa_bar <- plotly::renderPlotly({
      md     <- moran_data()
      z_y    <- scale(df$pct_acueducto)[, 1]
      z_l    <- scale(md$lag_y)[, 1]
      p_local <- md$lm_res[, "Pr(z != E(Ii))"]
      
      cluster <- dplyr::case_when(
        z_y >= 0 & z_l >= 0 & p_local < 0.05 ~ "HH",
        z_y <  0 & z_l <  0 & p_local < 0.05 ~ "LL",
        z_y >= 0 & z_l <  0 & p_local < 0.05 ~ "HL",
        z_y <  0 & z_l >= 0 & p_local < 0.05 ~ "LH",
        TRUE                                   ~ "No sig."
      )
      
      df_bar <- as.data.frame(table(cluster)) |>
        dplyr::rename(Cluster = cluster, N = Freq) |>
        dplyr::arrange(dplyr::desc(N))
      
      pal_vec <- c(
        HH = "#2166ac", LL = "#d6604d",
        HL = "#74add1", LH = "#f4a261", `No sig.` = "grey70"
      )
      
      p <- ggplot2::ggplot(
        df_bar,
        ggplot2::aes(
          x = stats::reorder(Cluster, N), y = N,
          fill = Cluster, text = paste0(Cluster, ": ", N, " municipios")
        )
      ) +
        ggplot2::geom_col(show.legend = FALSE, alpha = 0.9) +
        ggplot2::scale_fill_manual(values = pal_vec) +
        ggplot2::coord_flip() +
        ggplot2::labs(
          x = "", y = "Municipios",
          title = "Distribución de clusters LISA"
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = "text") |>
        plotly::layout(showlegend = FALSE)
    })
    
  })
}