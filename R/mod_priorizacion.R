# ══════════════════════════════════════════════════════════════════════════════
#  R/mod_priorizacion.R — Módulo: Priorización Territorial
#  Expone: mod_priorizacion_ui(id) / mod_priorizacion_server(id, df, df_sf, pals, tema_gg, cfg, rf_preds)
#  rf_preds: reactive con las predicciones del módulo RF (puede ser NULL)
# ══════════════════════════════════════════════════════════════════════════════

# ── Función central de scoring (sin lógica duplicada) ─────────────────────────
calcular_score_priorizacion <- function(df_in, cfg) {
  df_in |>
    dplyr::mutate(
      # Normalize 0–100 para cada componente (mayor score = más crítico)
      score_cob   = 100 - pct_acueducto,
      score_ipm   = scales::rescale(IPM,  to = c(0, 100),
                                    from = c(0, max(IPM,  na.rm = TRUE))),
      score_irca  = scales::rescale(IRCA, to = c(0, 100),
                                    from = c(0, max(IRCA, na.rm = TRUE))),
      score_san   = 100 - pct_alcantarillado,
      # Score compuesto: ponderaciones fijas (pueden moverse a config)
      score_total = 0.50 * score_cob +
                    0.25 * score_ipm +
                    0.15 * score_irca +
                    0.10 * score_san,
      # Categoría de prioridad
      prioridad = dplyr::case_when(
        pct_acueducto <  cfg$priorizacion$critico_acueducto ~ "Crítica",
        pct_acueducto <  cfg$priorizacion$alto_acueducto    ~ "Alta",
        pct_acueducto <  cfg$priorizacion$medio_acueducto   ~ "Media",
        TRUE                                                ~ "Normal"
      ),
      prioridad = factor(prioridad, levels = cfg$priorizacion$niveles)
    )
}

# ══════════════════════════════════════════════════════════════════════════════
mod_priorizacion_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      br(),
      page_title(
        "Priorización Territorial",
        "Score multidimensional, comparación RF vs Kriging y municipios críticos."
      ),
      tags$hr(class = "divider"),

      # ── KPIs de resumen ────────────────────────────────────────────────
      section_header("1", "Resumen ejecutivo",
                     "Municipios por categoría de prioridad"),
      fluidRow(
        column(3,
          shinycssloaders::withSpinner(
            uiOutput(ns("kpi_criticos")), color = "#2166ac"
          )
        ),
        column(3,
          shinycssloaders::withSpinner(
            uiOutput(ns("kpi_altos")), color = "#2166ac"
          )
        ),
        column(3,
          shinycssloaders::withSpinner(
            uiOutput(ns("kpi_medios")), color = "#2166ac"
          )
        ),
        column(3,
          shinycssloaders::withSpinner(
            uiOutput(ns("kpi_normales")), color = "#2166ac"
          )
        )
      ),

      # ── Sección 2: Mapa + distribución por categoría ──────────────────
      section_header("2", "Mapa de priorización territorial",
                     "Municipios clasificados por nivel de atención prioritaria"),
      fluidRow(
        column(7,
          tags$h5("Mapa de prioridad",
                  style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
          shinycssloaders::withSpinner(
            leaflet::leafletOutput(ns("mapa_prio"), height = "460px"),
            color = "#2166ac"
          )
        ),
        column(5,
          tags$h5("Distribución por categoría y departamento",
                  style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("plot_prio_bar"), height = "460px"),
            color = "#2166ac"
          )
        )
      ),

      # ── Sección 3: Mapa score continuo ───────────────────────────────
      section_header("3", "Score de priorización (continuo)",
                     "Score compuesto: 50% cobertura · 25% IPM · 15% IRCA · 10% saneamiento"),
      fluidRow(
        column(7,
          tags$h5("Mapa de score",
                  style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
          shinycssloaders::withSpinner(
            leaflet::leafletOutput(ns("mapa_score"), height = "440px"),
            color = "#2166ac"
          )
        ),
        column(5,
          tags$h5("Top 15 municipios más críticos",
                  style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("plot_top15"), height = "440px"),
            color = "#2166ac"
          )
        )
      ),

      # ── Sección 4: Comparación RF vs observado ────────────────────────
      section_header("4", "Comparación: Predicción RF vs Observado",
                     "Municipios donde el RF detecta brecha respecto al valor real"),
      fluidRow(
        column(12,
          tags$div(
            id = ns("panel_rf_na"),
            style = "display:none;",
            tags$div(
              class = "metric-card card-rojo",
              tags$p(
                "ℹ️ Entrena el módulo de Random Forest para activar esta comparación.",
                style = "font-family:'Inter',sans-serif;color:#555;margin:0;"
              )
            )
          ),
          uiOutput(ns("panel_comparacion"))
        )
      ),

      # ── Sección 5: Tabla priorizada ───────────────────────────────────
      section_header("5", "Tabla priorizada de municipios",
                     "Ordenada por score descendente — filtra por departamento o categoría"),
      fluidRow(
        column(12,
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("tabla_prio")),
            color = "#2166ac"
          )
        )
      ),
      br()
    )
  )
}

# ══════════════════════════════════════════════════════════════════════════════
mod_priorizacion_server <- function(id, df, df_sf, pals, tema_gg, cfg, rf_preds) {
  moduleServer(id, function(input, output, session) {

    # ── Dataset con score calculado (estático, no depende de RF) ──────────
    df_prio <- reactive({
      df |>
        dplyr::select(
          MPIO_CNMBR, DPTO_CNMBR, lon, lat,
          pct_acueducto, pct_alcantarillado, pct_energia,
          IPM, IRCA
        ) |>
        tidyr::drop_na(pct_acueducto, IPM, IRCA, pct_alcantarillado) |>
        calcular_score_priorizacion(cfg)
    })

    # ── KPIs ──────────────────────────────────────────────────────────────
    output$kpi_criticos <- renderUI({
      n <- sum(df_prio()$prioridad == "Crítica")
      kpi_card(
        valor = n,
        label = paste0("Municipios CRÍTICOS\n(acueducto < ",
                       cfg$priorizacion$critico_acueducto, "%)"),
        color = "#d7191c", icon = "🚨"
      )
    })

    output$kpi_altos <- renderUI({
      n <- sum(df_prio()$prioridad == "Alta")
      kpi_card(
        valor = n,
        label = paste0("Municipios ALTA prioridad\n(<",
                       cfg$priorizacion$alto_acueducto, "%)"),
        color = "#fdae61", icon = "⚠️"
      )
    })

    output$kpi_medios <- renderUI({
      n <- sum(df_prio()$prioridad == "Media")
      kpi_card(
        valor = n,
        label = paste0("Municipios MEDIA prioridad\n(<",
                       cfg$priorizacion$medio_acueducto, "%)"),
        color = "#a0a000", icon = "📋"
      )
    })

    output$kpi_normales <- renderUI({
      n <- sum(df_prio()$prioridad == "Normal")
      kpi_card(
        valor = n,
        label = "Municipios COBERTURA ADECUADA",
        color = "#4dac26", icon = "✅"
      )
    })

    # ── Mapa de prioridad ─────────────────────────────────────────────
    output$mapa_prio <- leaflet::renderLeaflet({
      dp <- df_prio()

      pal_p <- leaflet::colorFactor(
        palette = cfg$priorizacion$colores,
        levels  = cfg$priorizacion$niveles,
        na.color = "grey80"
      )

      leaflet::leaflet(dp) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 5,
          color = "white", weight = 0.5,
          fillColor   = ~pal_p(prioridad),
          fillOpacity = 0.88,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Depto: ", DPTO_CNMBR, "<br>",
            "Cobertura: <b>", round(pct_acueducto, 1), "%</b><br>",
            "IPM: ", round(IPM, 1), " | IRCA: ", round(IRCA, 1), "<br>",
            "Score: <b>", round(score_total, 1), "</b><br>",
            "Prioridad: <b>", as.character(prioridad), "</b>"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_p,
          values = ~prioridad, title = "Prioridad", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })

    # ── Barras: distribución por depto ────────────────────────────────
    output$plot_prio_bar <- plotly::renderPlotly({
      dp <- df_prio()

      df_bar <- dp |>
        dplyr::count(DPTO_CNMBR, prioridad) |>
        dplyr::group_by(DPTO_CNMBR) |>
        dplyr::mutate(pct = n / sum(n)) |>
        dplyr::ungroup()

      dep_order <- dp |>
        dplyr::group_by(DPTO_CNMBR) |>
        dplyr::summarise(crit = sum(prioridad %in% c("Crítica", "Alta"))) |>
        dplyr::arrange(crit) |>
        dplyr::pull(DPTO_CNMBR)

      df_bar <- df_bar |>
        dplyr::mutate(DPTO_CNMBR = factor(DPTO_CNMBR, levels = dep_order))

      pal_vec <- stats::setNames(
        cfg$priorizacion$colores,
        cfg$priorizacion$niveles
      )

      p <- ggplot2::ggplot(
        df_bar,
        ggplot2::aes(
          x    = pct, y = DPTO_CNMBR,
          fill = prioridad,
          text = paste0(prioridad, ": ", n, " mpios (", round(pct * 100), "%)")
        )
      ) +
        ggplot2::geom_col(position = "stack", alpha = 0.9) +
        ggplot2::scale_fill_manual(values = pal_vec) +
        ggplot2::scale_x_continuous(labels = scales::percent) +
        ggplot2::labs(
          x = "% municipios", y = "",
          title = "Distribución de prioridad por departamento",
          fill  = "Categoría"
        ) +
        tema_gg +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(size = 7),
          legend.position = "bottom"
        )
      plotly::ggplotly(p, tooltip = "text")
    })

    # ── Mapa score continuo ───────────────────────────────────────────
    output$mapa_score <- leaflet::renderLeaflet({
      dp <- df_prio()

      pal_sc <- leaflet::colorNumeric(
        grDevices::colorRampPalette(
          c("#a6d96a", "#ffffbf", "#fdae61", "#d7191c")
        )(100),
        domain = c(0, 100), na.color = "transparent"
      )

      leaflet::leaflet(dp) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 5,
          color = "white", weight = 0.5,
          fillColor   = ~pal_sc(score_total),
          fillOpacity = 0.88,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Score total: <b>", round(score_total, 1), "</b><br>",
            "Cobertura: ", round(pct_acueducto, 1), "% | IPM: ",
            round(IPM, 1), " | IRCA: ", round(IRCA, 1)
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_sc, values = ~score_total,
          title = "Score priorización", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })

    # ── Top 15 ───────────────────────────────────────────────────────
    output$plot_top15 <- plotly::renderPlotly({
      dp <- df_prio() |>
        dplyr::arrange(dplyr::desc(score_total)) |>
        dplyr::slice_head(n = 15)

      pal_prio_vec <- stats::setNames(
        cfg$priorizacion$colores,
        cfg$priorizacion$niveles
      )

      p <- ggplot2::ggplot(
        dp,
        ggplot2::aes(
          x    = stats::reorder(MPIO_CNMBR, score_total),
          y    = score_total,
          fill = prioridad,
          text = paste0(
            MPIO_CNMBR, " (", DPTO_CNMBR, ")\n",
            "Score: ", round(score_total, 1), "\n",
            "Cobertura: ", round(pct_acueducto, 1), "%"
          )
        )
      ) +
        ggplot2::geom_col(alpha = 0.9, show.legend = TRUE) +
        ggplot2::scale_fill_manual(values = pal_prio_vec) +
        ggplot2::coord_flip() +
        ggplot2::labs(
          x = "", y = "Score de priorización",
          title = "Top 15 municipios más críticos",
          fill  = "Categoría"
        ) +
        tema_gg +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(size = 8),
          legend.position = "bottom"
        )
      plotly::ggplotly(p, tooltip = "text")
    })

    # ── Panel comparación RF (condicional) ────────────────────────────
    output$panel_comparacion <- renderUI({
      ns <- session$ns
      preds <- if (!is.null(rf_preds)) tryCatch(rf_preds(), error = function(e) NULL) else NULL

      if (is.null(preds)) {
        return(tags$div(
          class = "metric-card card-rojo",
          tags$p(
            "ℹ️ Entrena el módulo de Random Forest para ver la comparación RF vs datos observados.",
            style = "font-family:'Inter',sans-serif;color:#555;margin:0;"
          )
        ))
      }

      tagList(
        fluidRow(
          column(6,
            tags$h5("Mapa: brecha RF vs observado",
                    style = "font-family:'Poppins',sans-serif;font-weight:600;
                             color:#1a2e4a;margin-bottom:8px;"),
            leaflet::leafletOutput(ns("mapa_brecha"), height = "420px")
          ),
          column(6,
            tags$h5("Municipios con mayor subestimación por RF",
                    style = "font-family:'Poppins',sans-serif;font-weight:600;
                             color:#1a2e4a;margin-bottom:8px;"),
            plotly::plotlyOutput(ns("plot_brecha_top"), height = "420px")
          )
        )
      )
    })

    output$mapa_brecha <- leaflet::renderLeaflet({
      preds <- if (!is.null(rf_preds)) tryCatch(rf_preds(), error = function(e) NULL) else NULL
      req(!is.null(preds))

      dp    <- df_prio()
      merged <- preds |>
        dplyr::left_join(
          dp |> dplyr::select(MPIO_CNMBR, score_total, prioridad),
          by = "MPIO_CNMBR"
        ) |>
        dplyr::mutate(brecha = pred_rf - pct_acueducto)

      lim_b <- max(abs(merged$brecha), na.rm = TRUE)
      pal_b <- leaflet::colorNumeric(
        grDevices::colorRampPalette(
          c(cfg$colors$danger, "white", cfg$colors$primary)
        )(200),
        domain   = c(-lim_b, lim_b),
        na.color = "transparent"
      )

      leaflet::leaflet(merged) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 5,
          color = "white", weight = 0.5,
          fillColor   = ~pal_b(brecha),
          fillOpacity = 0.88,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Observado: ", round(pct_acueducto, 1), "%<br>",
            "RF predicho: ", round(pred_rf, 1), "%<br>",
            "Brecha: <b>", round(brecha, 1), " pp</b>"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_b, values = ~brecha,
          title = "Brecha RF (pp)", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })

    output$plot_brecha_top <- plotly::renderPlotly({
      preds <- if (!is.null(rf_preds)) tryCatch(rf_preds(), error = function(e) NULL) else NULL
      req(!is.null(preds))

      dp <- df_prio()
      merged <- preds |>
        dplyr::left_join(
          dp |> dplyr::select(MPIO_CNMBR, prioridad),
          by = "MPIO_CNMBR"
        ) |>
        dplyr::mutate(brecha = pred_rf - pct_acueducto) |>
        dplyr::arrange(brecha) |>
        dplyr::slice_head(n = 15)

      pal_prio_vec <- stats::setNames(
        cfg$priorizacion$colores,
        cfg$priorizacion$niveles
      )

      p <- ggplot2::ggplot(
        merged,
        ggplot2::aes(
          x    = stats::reorder(MPIO_CNMBR, brecha),
          y    = brecha,
          fill = prioridad,
          text = paste0(
            MPIO_CNMBR, "\nObs: ", round(pct_acueducto, 1),
            "% | RF: ", round(pred_rf, 1), "%\nBrecha: ",
            round(brecha, 1), " pp"
          )
        )
      ) +
        ggplot2::geom_col(alpha = 0.9) +
        ggplot2::scale_fill_manual(values = pal_prio_vec, na.value = "grey60") +
        ggplot2::coord_flip() +
        ggplot2::labs(
          x = "", y = "Brecha RF − observado (pp)",
          title = "Top 15: mayor subestimación del RF",
          fill  = "Prioridad"
        ) +
        tema_gg +
        ggplot2::theme(
          axis.text.y     = ggplot2::element_text(size = 8),
          legend.position = "bottom"
        )
      plotly::ggplotly(p, tooltip = "text")
    })

    # ── Tabla priorizada ──────────────────────────────────────────────
    output$tabla_prio <- DT::renderDataTable({
      dp <- df_prio() |>
        dplyr::arrange(dplyr::desc(score_total)) |>
        dplyr::select(
          DPTO_CNMBR, MPIO_CNMBR,
          pct_acueducto, IPM, IRCA,
          pct_alcantarillado, score_total, prioridad
        ) |>
        dplyr::mutate(
          dplyr::across(where(is.numeric), ~round(.x, 2)),
          prioridad = as.character(prioridad)
        ) |>
        dplyr::rename(
          Departamento        = DPTO_CNMBR,
          Municipio           = MPIO_CNMBR,
          `Acueducto (%)`     = pct_acueducto,
          `Alcant. (%)`       = pct_alcantarillado,
          `Score`             = score_total,
          `Prioridad`         = prioridad
        )

      colores_prio <- stats::setNames(
        cfg$priorizacion$colores,
        cfg$priorizacion$niveles
      )

      DT::datatable(
        dp,
        filter  = "top",
        options = list(
          pageLength = 12, scrollX = TRUE,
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
        ) |>
        DT::formatStyle(
          "Prioridad",
          backgroundColor = DT::styleEqual(
            names(colores_prio),
            unname(colores_prio)
          ),
          color = DT::styleEqual(
            c("Crítica", "Alta", "Media", "Normal"),
            c("white",   "#333",  "#333",  "#333")
          ),
          fontWeight = "bold"
        ) |>
        DT::formatStyle(
          "Score",
          background         = DT::styleColorBar(c(0, 100), "#fdae61"),
          backgroundSize     = "98% 60%",
          backgroundRepeat   = "no-repeat",
          backgroundPosition = "center"
        )
    })

  })
}
