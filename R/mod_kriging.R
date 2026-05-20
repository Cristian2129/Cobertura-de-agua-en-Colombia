# ══════════════════════════════════════════════════════════════════════════════
#  R/mod_kriging.R — Módulo: Kriging Ordinario y Universal
#  Reproyecta a EPSG:3116 (MAGNA-SIRGAS / Colombia) para variogramas en metros.
#  Expone: mod_kriging_ui(id) / mod_kriging_server(id, df_sf, tema_gg, cfg, bbox)
# ══════════════════════════════════════════════════════════════════════════════

mod_kriging_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      br(),
      page_title(
        "Interpolación por Kriging",
        "Variograma empírico, ajuste del modelo y predicción espacial."
      ),
      tags$hr(class = "divider"),
      
      # ── Panel de control ────────────────────────────────────────────────
      fluidRow(
        column(12,
               tags$div(
                 class = "metric-card card-azul",
                 tags$h5("⚙️ Configuración del Kriging"),
                 fluidRow(
                   column(4,
                          shiny::selectInput(
                            ns("kriging_tipo"),
                            "Tipo de Kriging",
                            choices  = c(
                              "Kriging Ordinario"  = "ordinario",
                              "Kriging Universal"  = "universal"
                            ),
                            selected = "ordinario"
                          ),
                          # Info covariables para Universal
                          shiny::conditionalPanel(
                            condition = paste0("input['", ns("kriging_tipo"), "'] == 'universal'"),
                            tags$div(
                              style = "background:#f0f7ff;border-radius:8px;padding:10px 12px;
                             border:1px solid #c0d8f0;margin-top:4px;",
                              tags$p(
                                style = "font-family:'Inter',sans-serif;font-size:0.82em;
                               color:#555;margin:0;",
                                "Trend: pct_acueducto ~",
                                tags$b(paste(cfg$kriging$covars_universal, collapse = " + "))
                              ),
                              tags$p(
                                style = "font-family:'Inter',sans-serif;font-size:0.78em;
                               color:#888;margin:4px 0 0 0;",
                                "Variables definidas en config.R · cfg$kriging$covars_universal"
                              )
                            )
                          )
                   ),
                   column(4,
                          shiny::selectInput(
                            ns("vgm_modelo"),
                            "Modelo de variograma",
                            choices  = cfg$kriging$vgm_modelos,
                            selected = cfg$kriging$vgm_modelos[1]
                          ),
                          tags$p(
                            style = "font-family:'Inter',sans-serif;font-size:0.80em;
                           color:#666;margin-top:4px;",
                            "📐 Proyección: EPSG:3116 (MAGNA-SIRGAS Colombia) — distancias en metros"
                          )
                   ),
                   column(4,
                          tags$br(),
                          shiny::actionButton(
                            ns("run_kriging"),
                            "▶ Ejecutar Kriging",
                            class = "btn btn-primary",
                            style = "width:100%;font-family:'Poppins',sans-serif;
                           font-weight:600;margin-top:6px;"
                          )
                   )
                 )
               )
        )
      ),
      
      # ── Sección 1: Variograma ────────────────────────────────────────────
      section_header("1", "Variograma empírico y modelo ajustado",
                     "Semivarianza en función de la distancia — distancias en km"),
      fluidRow(
        column(7,
               shinycssloaders::withSpinner(
                 plotOutput(ns("plot_variograma"), height = "380px"),
                 color = "#2166ac"
               )
        ),
        column(5,
               tags$h5("Parámetros del modelo ajustado",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 shiny::tableOutput(ns("tabla_vgm")),
                 color = "#2166ac"
               ),
               br(),
               tags$h5("Métricas de validación cruzada (Leave-One-Out)",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 uiOutput(ns("kpi_cv_kriging")),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 2: Mapas ────────────────────────────────────────────────
      section_header("2", "Mapa de predicción e incertidumbre",
                     "Estimación Kriging sobre grid Colombia · resolución ~30 km"),
      fluidRow(
        column(6,
               tags$h5("Predicción Kriging (%)",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_pred"), height = "460px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Incertidumbre (desviación estándar de predicción)",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_var"), height = "460px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 3: Comparación OK vs UK ─────────────────────────────────
      section_header("3", "Comparación Kriging Ordinario vs Universal",
                     "Ejecuta ambos tipos para comparar predicciones y variogramas"),
      fluidRow(
        column(12,
               uiOutput(ns("panel_comparacion"))
        )
      ),
      br()
    )
  )
}

# ══════════════════════════════════════════════════════════════════════════════
mod_kriging_server <- function(id, df_sf, tema_gg, cfg, bbox) {
  moduleServer(id, function(input, output, session) {
    
    # ── Helper: construir grid en CRS proyectado y retornar lon/lat ────────
    build_grid_proyectado <- function(bbox_wgs84, grid_res_km, crs_proj,
                                      covars_df = NULL) {
      # 1. Grid en WGS84 — resolución aproximada (0.3° ≈ 30 km)
      grid_res_deg <- grid_res_km / 111.0
      lon_seq <- seq(bbox_wgs84$lon_min, bbox_wgs84$lon_max, by = grid_res_deg)
      lat_seq <- seq(bbox_wgs84$lat_min, bbox_wgs84$lat_max, by = grid_res_deg)
      grid_wgs <- expand.grid(lon = lon_seq, lat = lat_seq)
      
      # 2. Filtrar puntos dentro de Colombia
      colombia <- tryCatch(
        rnaturalearth::ne_countries(
          scale = "medium", country = "Colombia", returnclass = "sf"
        ),
        error = function(e) NULL
      )
      pts_sf <- sf::st_as_sf(grid_wgs, coords = c("lon", "lat"), crs = 4326)
      if (!is.null(colombia)) {
        dentro <- sf::st_within(pts_sf, colombia, sparse = FALSE)[, 1]
        grid_wgs <- grid_wgs[dentro, ]
        pts_sf   <- pts_sf[dentro, ]
      }
      
      # 3. Reproyectar a CRS métrico
      pts_proj <- sf::st_transform(pts_sf, crs_proj)
      coords_proj <- sf::st_coordinates(pts_proj)
      
      grid_proj <- data.frame(
        x   = coords_proj[, 1],
        y   = coords_proj[, 2],
        lon = grid_wgs$lon,
        lat = grid_wgs$lat
      )
      
      # 4. Añadir covariables si se requiere (UK — mediana nacional)
      if (!is.null(covars_df)) {
        for (cv in names(covars_df)) {
          grid_proj[[cv]] <- covars_df[[cv]]
        }
      }
      
      grid_proj
    }
    
    # ── Helper: ejecutar un Kriging completo (reutilizable OK/UK) ──────────
    run_kriging_pipeline <- function(df_sf_in, tipo, vgm_modelo,
                                     covars_universal, bbox_wgs84,
                                     grid_res_km, crs_proj, nmax) {
      
      # 1. Reproyectar datos a CRS métrico
      df_proj <- sf::st_transform(df_sf_in, crs_proj)
      coords  <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(df_proj)))
      df_proj$x <- coords[, 1]
      df_proj$y <- coords[, 2]
      df_sp <- as(df_proj, "Spatial")
      
      # 2. Fórmula
      formula_vgm <- if (tipo == "universal") {
        stats::as.formula(paste(
          "pct_acueducto ~",
          paste(covars_universal, collapse = " + ")
        ))
      } else {
        pct_acueducto ~ 1
      }
      
      # 3. Variograma empírico — usa coordenadas proyectadas automáticamente
      vgm_emp <- gstat::variogram(formula_vgm, data = df_sp)
      
      # Distancias en metros → convertir a km para display
      vgm_emp_km        <- vgm_emp
      vgm_emp_km$dist   <- vgm_emp$dist / 1000
      
      gamma_vals <- vgm_emp$gamma
      gamma_max  <- max(gamma_vals, na.rm = TRUE)
      gamma_min  <- min(gamma_vals[gamma_vals > 0], na.rm = TRUE)
      range_est  <- vgm_emp$dist[which.max(gamma_vals)]
      
      # 4. Ajuste del variograma
      vgm_init <- gstat::vgm(
        psill  = gamma_max * 0.85,
        model  = vgm_modelo,
        range  = range_est * 0.6,
        nugget = gamma_min * 0.3
      )
      
      vgm_fit <- tryCatch(
        gstat::fit.variogram(vgm_emp, model = vgm_init, fit.method = 7),
        error = function(e) {
          shiny::showNotification(
            paste("Ajuste falló con", vgm_modelo, "— fallback a Sph."),
            type = "warning", duration = 5
          )
          gstat::vgm(
            psill  = gamma_max * 0.8, model = "Sph",
            range  = range_est * 0.5, nugget = gamma_min * 0.5
          )
        }
      )
      
      # Versión km del variograma ajustado para display
      vgm_fit_km        <- vgm_fit
      vgm_fit_km$range  <- vgm_fit$range / 1000
      
      # 5. Construir grid en proyectado
      covars_df <- if (tipo == "universal") {
        vals <- lapply(covars_universal, function(cv) median(df_sf_in[[cv]], na.rm = TRUE))
        stats::setNames(as.data.frame(vals), covars_universal)
      } else NULL
      
      grid_proj <- build_grid_proyectado(
        bbox_wgs84  = bbox_wgs84,
        grid_res_km = grid_res_km,
        crs_proj    = crs_proj,
        covars_df   = covars_df
      )
      
      # Crear SpatialPointsDataFrame en coordenadas proyectadas
      # NOTA: NO usar gridded() <- TRUE — tras filtrar Colombia y reproyectar
      # el grid deja de ser equiespaciado y sp lanza "coordinate intervals are
      # not constant". krige() acepta SpatialPointsDataFrame como newdata.
      grid_sp <- grid_proj[, !names(grid_proj) %in% c("lon", "lat"), drop = FALSE]
      
      # Añadir covariables ANTES de sp::coordinates() (Universal Kriging)
      # Una vez asignadas las coords el objeto deja de ser un data.frame plano
      if (tipo == "universal") {
        for (cv in covars_universal) {
          grid_sp[[cv]] <- grid_proj[[cv]]
        }
      }
      
      sp::coordinates(grid_sp) <- ~x + y
      sp::proj4string(grid_sp) <- sp::CRS(sp::proj4string(df_sp))
      # Sin gridded() <- TRUE: SpatialPointsDataFrame es suficiente para krige()
      
      # 6. Kriging
      krig_res <- gstat::krige(
        formula_vgm,
        locations   = df_sp,
        newdata     = grid_sp,
        model       = vgm_fit,
        nmax        = nmax,
        debug.level = 0
      )
      
      krig_df        <- as.data.frame(krig_res)
      # Añadir lon/lat WGS84 para leaflet
      krig_df$lon    <- grid_proj$lon[seq_len(nrow(krig_df))]
      krig_df$lat    <- grid_proj$lat[seq_len(nrow(krig_df))]
      krig_df$pred   <- pmax(0, pmin(100, krig_df$var1.pred))
      krig_df$sd_pred <- sqrt(pmax(0, krig_df$var1.var))
      
      list(
        tipo        = tipo,
        vgm_emp     = vgm_emp_km,      # distancias en km (display)
        vgm_emp_m   = vgm_emp,         # metros (cálculo interno)
        vgm_fit     = vgm_fit,         # metros
        vgm_fit_km  = vgm_fit_km,      # km (display)
        krig_df     = krig_df
      )
    }
    
    # ── Historial de resultados (guarda OK y UK para comparación) ──────────
    resultados <- shiny::reactiveValues(
      ultimo = NULL,
      ok     = NULL,
      uk     = NULL
    )
    
    # ── Reactive principal ─────────────────────────────────────────────────
    observeEvent(input$run_kriging, {
      shiny::withProgress(message = "Ejecutando Kriging...", value = 0, {
        
        tryCatch({
          # Filtrar NAs en variables clave
          vars_req <- c("pct_acueducto", "lon", "lat")
          if (input$kriging_tipo == "universal")
            vars_req <- c(vars_req, cfg$kriging$covars_universal)
          
          df_clean <- df_sf |>
            dplyr::filter(dplyr::across(
              dplyr::any_of(vars_req), ~ !is.na(.x)
            ))
          
          shiny::incProgress(0.1, message = "Calculando variograma...")
          
          res <- run_kriging_pipeline(
            df_sf_in          = df_clean,
            tipo              = input$kriging_tipo,
            vgm_modelo        = input$vgm_modelo,
            covars_universal  = cfg$kriging$covars_universal,
            bbox_wgs84        = bbox,
            grid_res_km       = cfg$kriging$grid_res_km,
            crs_proj          = cfg$kriging$crs_proyectado,
            nmax              = cfg$kriging$nmax
          )
          
          shiny::incProgress(0.7, message = "Finalizando...")
          
          resultados$ultimo <- res
          if (input$kriging_tipo == "ordinario") resultados$ok <- res
          if (input$kriging_tipo == "universal")  resultados$uk <- res
          
        }, error = function(e) {
          shiny::showNotification(
            paste("Error en Kriging:", e$message),
            type = "error", duration = 12
          )
        })
      })
    })
    
    # ── Variograma ─────────────────────────────────────────────────────────
    output$plot_variograma <- renderPlot({
      kr <- resultados$ultimo
      if (is.null(kr)) {
        return(
          ggplot2::ggplot() +
            ggplot2::annotate("text", x = 0.5, y = 0.5,
                              label = "Ejecuta el Kriging para ver el variograma",
                              size = 5, color = "grey60") +
            ggplot2::theme_void()
        )
      }
      
      # Línea del modelo ajustado en km
      vfit_line_km <- gstat::variogramLine(
        kr$vgm_fit,
        maxdist = max(kr$vgm_emp_m$dist)
      )
      vfit_line_km$dist <- vfit_line_km$dist / 1000
      
      ggplot2::ggplot() +
        ggplot2::geom_line(
          data = vfit_line_km,
          ggplot2::aes(x = dist, y = gamma),
          color = cfg$colors$danger, linewidth = 1.2
        ) +
        ggplot2::geom_point(
          data = kr$vgm_emp,
          ggplot2::aes(x = dist, y = gamma, size = np),
          color = cfg$colors$primary, alpha = 0.85
        ) +
        ggplot2::scale_size_continuous(name = "N pares", range = c(2, 8)) +
        ggplot2::labs(
          x        = "Distancia (km)",
          y        = "Semivarianza",
          title    = paste("Variograma —", toupper(kr$tipo)),
          subtitle = paste0(
            "Nugget: ",    round(kr$vgm_fit$psill[1], 2),
            " | Sill total: ", round(sum(kr$vgm_fit$psill), 2),
            " | Rango: ~", round(kr$vgm_fit_km$range[2], 1), " km",
            " | Modelo: ",  kr$vgm_fit$model[2]
          )
        ) +
        tema_gg
    })
    
    # ── Tabla parámetros variograma ────────────────────────────────────────
    output$tabla_vgm <- renderTable({
      kr <- resultados$ultimo
      if (is.null(kr)) return(NULL)
      vf    <- kr$vgm_fit
      vf_km <- kr$vgm_fit_km
      data.frame(
        Componente = c("Nugget (efecto pepita)",
                       "Sill parcial (meseta)",
                       "Sill total",
                       "Range (rango efectivo)"),
        Valor      = c(round(vf$psill[1], 2),
                       round(vf$psill[2], 2),
                       round(sum(vf$psill), 2),
                       round(vf_km$range[2], 1)),
        Unidad     = c("varianza (%²)", "varianza (%²)",
                       "varianza (%²)", "km")
      )
    }, striped = TRUE, hover = TRUE, bordered = TRUE)
    
    # ── KPIs de validación cruzada (LOO) ──────────────────────────────────
    output$kpi_cv_kriging <- renderUI({
      kr <- resultados$ultimo
      if (is.null(kr)) {
        return(tags$p(
          "Ejecuta el Kriging para ver métricas de validación.",
          style = "color:#888;font-family:'Inter',sans-serif;font-size:0.85em;"
        ))
      }
      
      # LOO CV usando los datos originales (rápido con nmax limitado)
      tryCatch({
        vars_req <- c("pct_acueducto", "lon", "lat")
        if (kr$tipo == "universal")
          vars_req <- c(vars_req, cfg$kriging$covars_universal)
        
        df_clean <- df_sf |>
          dplyr::filter(dplyr::across(dplyr::any_of(vars_req), ~!is.na(.x)))
        
        df_proj  <- sf::st_transform(df_clean, cfg$kriging$crs_proyectado)
        coords   <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(df_proj)))
        df_proj$x <- coords[, 1]
        df_proj$y <- coords[, 2]
        df_sp    <- as(df_proj, "Spatial")
        
        formula_vc <- if (kr$tipo == "universal") {
          stats::as.formula(paste(
            "pct_acueducto ~",
            paste(cfg$kriging$covars_universal, collapse = " + ")
          ))
        } else {
          pct_acueducto ~ 1
        }
        
        cv_res <- gstat::krige.cv(
          formula_vc,
          locations   = df_sp,
          model       = kr$vgm_fit,
          nmax        = cfg$kriging$nmax,
          nfold       = 10,
          verbose     = FALSE
        )
        cv_df   <- as.data.frame(cv_res)
        rmse_cv <- sqrt(mean(cv_df$residual^2, na.rm = TRUE))
        mae_cv  <- mean(abs(cv_df$residual), na.rm = TRUE)
        r2_cv   <- 1 - sum(cv_df$residual^2, na.rm = TRUE) /
          sum((cv_df$observed - mean(cv_df$observed, na.rm = TRUE))^2,
              na.rm = TRUE)
        
        fluidRow(
          column(4, kpi_card(
            valor = round(rmse_cv, 2),
            label = "RMSE CV-10 (pp)",
            color = "#d6604d", icon = "📉"
          )),
          column(4, kpi_card(
            valor = round(mae_cv, 2),
            label = "MAE CV-10 (pp)",
            color = "#f4a261", icon = "📏"
          )),
          column(4, kpi_card(
            valor = round(r2_cv, 3),
            label = "R² CV-10",
            color = if (r2_cv >= 0.6) "#4dac26" else "#f4a261",
            icon  = "🎯"
          ))
        )
      }, error = function(e) {
        tags$p(paste("CV no disponible:", e$message),
               style = "color:#d6604d;font-size:0.82em;")
      })
    })
    
    # ── Helper: mapa leaflet genérico ──────────────────────────────────────
    make_mapa_pred <- function(kr) {
      if (is.null(kr)) {
        return(
          leaflet::leaflet() |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
            leaflet::addControl(
              "<b style='color:#d6604d'>Ejecuta el Kriging primero</b>",
              position = "topright"
            ) |>
            leaflet::setView(lng = cfg$mapa$lon, lat = cfg$mapa$lat,
                             zoom = cfg$mapa$zoom)
        )
      }
      kdf   <- kr$krig_df
      pal_k <- leaflet::colorNumeric(
        rev(RColorBrewer::brewer.pal(11, "RdYlBu")),
        domain = c(0, 100), na.color = "transparent"
      )
      leaflet::leaflet(kdf) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 4,
          color = NA, fillColor = ~pal_k(pred), fillOpacity = 0.82,
          popup = ~paste0(
            "Kriging (", kr$tipo, "): <b>", round(pred, 1), "%</b><br>",
            "Incertidumbre (sd): ", round(sd_pred, 2)
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_k, values = ~pred,
          title = paste0("Kriging ", kr$tipo, " (%)"), opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    }
    
    make_mapa_var <- function(kr) {
      if (is.null(kr)) {
        return(
          leaflet::leaflet() |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
            leaflet::addControl(
              "<b style='color:#d6604d'>Ejecuta el Kriging primero</b>",
              position = "topright"
            ) |>
            leaflet::setView(lng = cfg$mapa$lon, lat = cfg$mapa$lat,
                             zoom = cfg$mapa$zoom)
        )
      }
      kdf   <- kr$krig_df
      pal_v <- leaflet::colorNumeric(
        RColorBrewer::brewer.pal(9, "YlOrRd"),
        domain   = range(kdf$sd_pred, na.rm = TRUE),
        na.color = "transparent"
      )
      leaflet::leaflet(kdf) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 4,
          color = NA, fillColor = ~pal_v(sd_pred), fillOpacity = 0.82,
          popup = ~paste0(
            "Incertidumbre (sd): <b>", round(sd_pred, 2), "</b><br>",
            "Predicción: ", round(pred, 1), "%"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_v, values = ~sd_pred,
          title = "Incertidumbre (sd)", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    }
    
    output$mapa_pred <- leaflet::renderLeaflet({ make_mapa_pred(resultados$ultimo) })
    output$mapa_var  <- leaflet::renderLeaflet({ make_mapa_var(resultados$ultimo)  })
    
    # ── Panel de comparación OK vs UK ──────────────────────────────────────
    output$panel_comparacion <- renderUI({
      ns <- session$ns
      ok <- resultados$ok
      uk <- resultados$uk
      
      if (is.null(ok) || is.null(uk)) {
        return(tags$div(
          class = "metric-card",
          style = "border-left-color:#888;",
          tags$p(
            "ℹ️ Ejecuta tanto el Kriging Ordinario como el Universal para ver la comparación.",
            style = "font-family:'Inter',sans-serif;color:#555;margin:0;"
          )
        ))
      }
      
      tagList(
        fluidRow(
          column(6,
                 tags$h5("Mapa Kriging Ordinario",
                         style = "font-family:'Poppins',sans-serif;font-weight:600;
                             color:#1a2e4a;margin-bottom:8px;"),
                 leaflet::leafletOutput(ns("mapa_ok"), height = "380px")
          ),
          column(6,
                 tags$h5("Mapa Kriging Universal",
                         style = "font-family:'Poppins',sans-serif;font-weight:600;
                             color:#1a2e4a;margin-bottom:8px;"),
                 leaflet::leafletOutput(ns("mapa_uk"), height = "380px")
          )
        ),
        br(),
        fluidRow(
          column(12,
                 tags$h5("Diferencia OK − UK (puntos positivos = OK predice más alto)",
                         style = "font-family:'Poppins',sans-serif;font-weight:600;
                             color:#1a2e4a;margin-bottom:8px;"),
                 leaflet::leafletOutput(ns("mapa_diff"), height = "380px")
          )
        )
      )
    })
    
    output$mapa_ok <- leaflet::renderLeaflet({ make_mapa_pred(resultados$ok) })
    output$mapa_uk <- leaflet::renderLeaflet({ make_mapa_pred(resultados$uk) })
    
    output$mapa_diff <- leaflet::renderLeaflet({
      ok <- resultados$ok
      uk <- resultados$uk
      req(!is.null(ok), !is.null(uk))
      
      # Unir por lon/lat redondeado
      ok_df <- ok$krig_df |>
        dplyr::select(lon, lat, pred) |>
        dplyr::mutate(rlon = round(lon, 4), rlat = round(lat, 4))
      uk_df <- uk$krig_df |>
        dplyr::select(lon, lat, pred) |>
        dplyr::mutate(rlon = round(lon, 4), rlat = round(lat, 4))
      
      diff_df <- dplyr::inner_join(ok_df, uk_df, by = c("rlon", "rlat"),
                                   suffix = c("_ok", "_uk")) |>
        dplyr::mutate(
          diferencia = pred_ok - pred_uk,
          lon = lon_ok, lat = lat_ok
        )
      
      lim_d <- max(abs(diff_df$diferencia), na.rm = TRUE)
      pal_d <- leaflet::colorNumeric(
        grDevices::colorRampPalette(
          c(cfg$colors$danger, "white", cfg$colors$primary)
        )(200),
        domain = c(-lim_d, lim_d), na.color = "transparent"
      )
      
      leaflet::leaflet(diff_df) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 4,
          color = NA, fillColor = ~pal_d(diferencia), fillOpacity = 0.82,
          popup = ~paste0(
            "OK: ", round(pred_ok, 1), "% | UK: ", round(pred_uk, 1), "%<br>",
            "Diferencia OK − UK: <b>", round(diferencia, 2), " pp</b>"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_d, values = ~diferencia,
          title = "OK − UK (pp)", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
  })
}