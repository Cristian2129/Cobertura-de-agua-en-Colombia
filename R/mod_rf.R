# ══════════════════════════════════════════════════════════════════════════════
#  R/mod_rf.R — Módulo: Random Forest Espacial
#  Mejoras:
#    · Spatial Block CV (k-means sobre coordenadas) — evita leakage espacial
#    · Tuning automático por OOB Error (grid search ligero)
#    · Importancia permutacional además de Gini (más honesta)
#    · Panel de CV espacial separado con RMSE por fold
#  Expone: mod_rf_ui(id) / mod_rf_server(id, df, df_sf, tema_gg, cfg)
# ══════════════════════════════════════════════════════════════════════════════

mod_rf_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      br(),
      page_title(
        "Random Forest Espacial",
        "Entrenamiento, validación espacial y predicción con Random Forest."
      ),
      tags$hr(class = "divider"),
      
      # ── Panel de control ────────────────────────────────────────────────
      fluidRow(
        column(12,
               tags$div(
                 class = "metric-card card-azul",
                 tags$h5("⚙️ Configuración del modelo"),
                 fluidRow(
                   column(3,
                          shiny::radioButtons(
                            ns("modo_split"),
                            "Tipo de validación",
                            choices = c(
                              "Split aleatorio"       = "aleatorio",
                              "Spatial Block CV"      = "spatial_cv"
                            ),
                            selected = "spatial_cv",
                            inline   = TRUE
                          ),
                          # Split aleatorio: slider de %
                          shiny::conditionalPanel(
                            condition = paste0("input['", ns("modo_split"), "'] == 'aleatorio'"),
                            shiny::sliderInput(
                              ns("train_pct"), "% entrenamiento",
                              min = 50, max = 90, value = 75, step = 5, post = "%"
                            )
                          ),
                          # Spatial CV: número de folds
                          shiny::conditionalPanel(
                            condition = paste0("input['", ns("modo_split"), "'] == 'spatial_cv'"),
                            shiny::sliderInput(
                              ns("cv_folds"), "Bloques espaciales (folds)",
                              min = 3, max = 10, value = 5, step = 1
                            )
                          )
                   ),
                   column(3,
                          shiny::numericInput(
                            ns("n_trees"), "Número de árboles",
                            value = 500, min = 100, max = 2000, step = 100
                          ),
                          shiny::checkboxInput(
                            ns("auto_tune"),
                            "Tuning automático (mtry + nodesize)",
                            value = FALSE
                          )
                   ),
                   column(3,
                          # mtry manual — se oculta si auto_tune activo
                          shiny::conditionalPanel(
                            condition = paste0("!input['", ns("auto_tune"), "']"),
                            shiny::numericInput(
                              ns("mtry"), "mtry (variables por split)",
                              value = 2, min = 1, max = 10, step = 1
                            ),
                            shiny::numericInput(
                              ns("min_node"), "min.node.size",
                              value = 5, min = 1, max = 30, step = 1
                            )
                          ),
                          shiny::conditionalPanel(
                            condition = paste0("input['", ns("auto_tune"), "']"),
                            tags$div(
                              class = "metric-card",
                              style = "border-left-color:#4dac26;padding:10px 12px;",
                              tags$p(
                                "🔍 Se probará un grid de mtry × nodesize (OOB).",
                                style = "font-family:'Inter',sans-serif;font-size:0.82em;
                               color:#555;margin:0;"
                              )
                            )
                          )
                   ),
                   column(3,
                          tags$br(),
                          shiny::actionButton(
                            ns("run_rf"), "▶ Entrenar modelo",
                            class = "btn btn-primary",
                            style = "width:100%;font-family:'Poppins',sans-serif;
                           font-weight:600;margin-top:6px;"
                          )
                   )
                 ),
                 # Selector de variables (dinámico)
                 fluidRow(
                   column(12, shiny::uiOutput(ns("selector_vars")))
                 )
               )
        )
      ),
      
      # ── Sección 1: KPIs ─────────────────────────────────────────────────
      section_header("1", "Métricas del modelo",
                     "RMSE, MAE y R² — test set aleatorio o promedio de folds espaciales"),
      fluidRow(
        column(3,
               shinycssloaders::withSpinner(uiOutput(ns("kpi_rmse")), color = "#2166ac")
        ),
        column(3,
               shinycssloaders::withSpinner(uiOutput(ns("kpi_mae")),  color = "#2166ac")
        ),
        column(3,
               shinycssloaders::withSpinner(uiOutput(ns("kpi_r2")),   color = "#2166ac")
        ),
        column(3,
               shinycssloaders::withSpinner(uiOutput(ns("kpi_oob")),  color = "#2166ac")
        )
      ),
      
      # ── Sección 2: Tuning (condicional) ──────────────────────────────────
      section_header("2", "Tuning automático de hiperparámetros",
                     "Grid search OOB: RMSE en función de mtry y min.node.size"),
      fluidRow(
        column(12,
               shinycssloaders::withSpinner(
                 uiOutput(ns("panel_tuning")), color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 3: Importancia ────────────────────────────────────────────
      section_header("3", "Importancia de variables y ajuste del modelo",
                     "Importancia permutacional (más honesta) y predicho vs observado"),
      fluidRow(
        column(6,
               tags$h5("Importancia permutacional",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_importance"), height = "380px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Predicho vs Observado",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_pred_obs"), height = "380px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 4: Residuos ──────────────────────────────────────────────
      section_header("4", "Análisis de residuos"),
      fluidRow(
        column(6,
               tags$h5("Distribución de residuos",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_resid_hist"), height = "320px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Residuos vs Predichos",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_resid_pred"), height = "320px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 5: Spatial CV (condicional) ──────────────────────────────
      section_header("5", "Validación cruzada espacial",
                     "RMSE por bloque espacial — detecta leakage y heterogeneidad"),
      fluidRow(
        column(7,
               tags$h5("RMSE por fold espacial",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 plotly::plotlyOutput(ns("plot_cv_folds"), height = "340px"),
                 color = "#2166ac"
               )
        ),
        column(5,
               tags$h5("Mapa de bloques espaciales",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_bloques"), height = "340px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 6: Mapas de predicción ────────────────────────────────────
      section_header("6", "Predicción espacial",
                     "Cobertura predicha por RF sobre todos los municipios"),
      fluidRow(
        column(6,
               tags$h5("Mapa de predicción RF",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_pred_rf"), height = "460px"),
                 color = "#2166ac"
               )
        ),
        column(6,
               tags$h5("Mapa de residuos espaciales",
                       style = "font-family:'Poppins',sans-serif;font-weight:600;
                           color:#1a2e4a;margin-bottom:8px;"),
               shinycssloaders::withSpinner(
                 leaflet::leafletOutput(ns("mapa_resid_rf"), height = "460px"),
                 color = "#2166ac"
               )
        )
      ),
      
      # ── Sección 7: Tabla ──────────────────────────────────────────────────
      section_header("7", "Tabla de predicciones por municipio"),
      fluidRow(
        column(12,
               shinycssloaders::withSpinner(
                 DT::dataTableOutput(ns("tabla_pred")),
                 color = "#2166ac"
               )
        )
      ),
      br()
    )
  )
}

# ══════════════════════════════════════════════════════════════════════════════
mod_rf_server <- function(id, df, df_sf, tema_gg, cfg) {
  moduleServer(id, function(input, output, session) {
    
    # ── Helper: asignar bloques espaciales por k-means ─────────────────────
    asignar_bloques_kmeans <- function(df_in, k, seed = 42) {
      coords <- as.matrix(df_in[, c("lon", "lat")])
      set.seed(seed)
      km <- stats::kmeans(coords, centers = k, nstart = 10, iter.max = 100)
      km$cluster
    }
    
    # ── Helper: evaluar modelo en un conjunto de datos ─────────────────────
    evaluar_modelo <- function(modelo, df_eval) {
      pred  <- predict(modelo, data = df_eval)$predictions
      pred  <- pmax(0, pmin(100, pred))
      resid <- df_eval$pct_acueducto - pred
      list(
        pred  = pred,
        resid = resid,
        rmse  = sqrt(mean(resid^2, na.rm = TRUE)),
        mae   = mean(abs(resid), na.rm = TRUE),
        r2    = 1 - sum(resid^2, na.rm = TRUE) /
          sum((df_eval$pct_acueducto -
                 mean(df_eval$pct_acueducto, na.rm = TRUE))^2,
              na.rm = TRUE)
      )
    }
    
    # ── Selector dinámico de variables ─────────────────────────────────────
    output$selector_vars <- renderUI({
      vars_candidatas <- names(df)[sapply(df, is.numeric)]
      vars_candidatas <- setdiff(
        vars_candidatas,
        c("pct_acueducto", "lon", "lat",
          cfg$rf$excluir_siempre,
          "med_ipm_ref", "med_irca_ref")
      )
      seleccionadas <- intersect(cfg$rf$features, vars_candidatas)
      
      tags$div(
        style = "margin-top:8px;",
        shiny::checkboxGroupInput(
          session$ns("vars_sel"),
          "Variables predictoras:",
          choices  = vars_candidatas,
          selected = seleccionadas,
          inline   = TRUE
        )
      )
    })
    
    # ── Reactive principal: entrenamiento ──────────────────────────────────
    rf_result <- eventReactive(input$run_rf, {
      req(input$vars_sel)
      
      shiny::withProgress(message = "Entrenando Random Forest...", value = 0, {
        
        tryCatch({
          vars <- input$vars_sel
          
          # Dataset limpio
          df_model <- df |>
            dplyr::select(
              MPIO_CNMBR, DPTO_CNMBR,
              pct_acueducto, lon, lat,
              dplyr::all_of(vars)
            ) |>
            tidyr::drop_na()
          
          n <- nrow(df_model)
          formula_rf <- stats::as.formula(
            paste("pct_acueducto ~", paste(vars, collapse = " + "))
          )
          
          # ── TUNING AUTOMÁTICO ─────────────────────────────────────────────
          best_mtry      <- min(input$mtry, length(vars))
          best_nodesize  <- input$min_node
          
          if (isTRUE(input$auto_tune)) {
            shiny::incProgress(0.05, message = "Tuning hiperparámetros (OOB)...")
            
            mtry_vals     <- cfg$rf$tune_mtry_values
            mtry_vals     <- mtry_vals[mtry_vals <= length(vars)]
            nodesize_vals <- cfg$rf$tune_nodesize_values
            tune_trees    <- cfg$rf$tune_trees
            
            grid <- expand.grid(
              mtry      = mtry_vals,
              nodesize  = nodesize_vals
            )
            
            oob_errors <- vapply(seq_len(nrow(grid)), function(i) {
              m <- ranger::ranger(
                formula   = formula_rf,
                data      = df_model,
                num.trees = tune_trees,
                mtry      = grid$mtry[i],
                min.node.size = grid$nodesize[i],
                seed      = cfg$rf$seed
              )
              m$prediction.error   # OOB MSE
            }, numeric(1))
            
            best_idx      <- which.min(oob_errors)
            best_mtry     <- grid$mtry[best_idx]
            best_nodesize <- grid$nodesize[best_idx]
            
            tune_df <- grid |>
              dplyr::mutate(
                oob_rmse  = sqrt(oob_errors),
                highlight = seq_len(nrow(grid)) == best_idx
              )
          } else {
            tune_df <- NULL
          }
          
          shiny::incProgress(0.2, message = "Ajustando modelo final...")
          
          # ── MODELO FINAL (importancia permutacional) ───────────────────────
          set.seed(cfg$rf$seed)
          modelo_final <- ranger::ranger(
            formula       = formula_rf,
            data          = df_model,
            num.trees     = input$n_trees,
            mtry          = best_mtry,
            min.node.size = best_nodesize,
            importance    = "permutation",   # más honesta que impurity
            seed          = cfg$rf$seed
          )
          
          # ── SPLIT Y/O SPATIAL CV ───────────────────────────────────────────
          modo <- input$modo_split
          
          if (modo == "aleatorio") {
            set.seed(cfg$rf$seed)
            idx_train <- sample(seq_len(n), floor(n * input$train_pct / 100))
            df_train  <- df_model[idx_train, ]
            df_test   <- df_model[-idx_train, ]
            
            m_test <- ranger::ranger(
              formula       = formula_rf,
              data          = df_train,
              num.trees     = input$n_trees,
              mtry          = best_mtry,
              min.node.size = best_nodesize,
              importance    = "permutation",
              seed          = cfg$rf$seed
            )
            ev          <- evaluar_modelo(m_test, df_test)
            rmse_global <- ev$rmse
            mae_global  <- ev$mae
            r2_global   <- ev$r2
            pred_test   <- ev$pred
            resid_test  <- ev$resid
            df_test_out <- df_test
            cv_df       <- NULL
            bloques_vec <- rep(NA_integer_, n)
            
          } else {
            # ── SPATIAL BLOCK CV ──────────────────────────────────────────
            shiny::incProgress(0.05, message = "Asignando bloques espaciales...")
            
            k_folds     <- input$cv_folds
            bloques_vec <- asignar_bloques_kmeans(df_model, k_folds, cfg$rf$seed)
            df_model$fold <- bloques_vec
            
            rmse_folds <- r2_folds <- mae_folds <- numeric(k_folds)
            all_pred   <- rep(NA_real_, n)
            all_resid  <- rep(NA_real_, n)
            
            shiny::incProgress(0.05, message = "Ejecutando CV espacial...")
            
            for (k in seq_len(k_folds)) {
              idx_test_k  <- which(bloques_vec == k)
              idx_train_k <- which(bloques_vec != k)
              df_tr_k  <- df_model[idx_train_k, ]
              df_te_k  <- df_model[idx_test_k,  ]
              
              m_k <- ranger::ranger(
                formula       = formula_rf,
                data          = df_tr_k,
                num.trees     = cfg$rf$trees_cv_espacial,
                mtry          = best_mtry,
                min.node.size = best_nodesize,
                seed          = cfg$rf$seed
              )
              ev_k <- evaluar_modelo(m_k, df_te_k)
              rmse_folds[k]   <- ev_k$rmse
              mae_folds[k]    <- ev_k$mae
              r2_folds[k]     <- ev_k$r2
              all_pred[idx_test_k]  <- ev_k$pred
              all_resid[idx_test_k] <- ev_k$resid
            }
            
            rmse_global <- mean(rmse_folds, na.rm = TRUE)
            mae_global  <- mean(mae_folds,  na.rm = TRUE)
            r2_global   <- mean(r2_folds,   na.rm = TRUE)
            pred_test   <- all_pred
            resid_test  <- all_resid
            df_test_out <- df_model   # CV usa todos los datos
            
            cv_df <- data.frame(
              fold     = seq_len(k_folds),
              rmse     = rmse_folds,
              mae      = mae_folds,
              r2       = r2_folds,
              n_test   = as.integer(table(bloques_vec))
            )
          }
          
          shiny::incProgress(0.3, message = "Predicción espacial completa...")
          
          # Predicciones sobre todo el dataset con modelo final
          pred_total <- predict(modelo_final, data = df_model)$predictions
          pred_total <- pmax(0, pmin(100, pred_total))
          
          df_model$pred_rf  <- pred_total
          df_model$resid_rf <- df_model$pct_acueducto - pred_total
          df_model$fold     <- bloques_vec
          
          # Importancia permutacional
          imp_df <- data.frame(
            variable    = names(ranger::importance(modelo_final)),
            importancia = as.numeric(ranger::importance(modelo_final))
          ) |>
            dplyr::arrange(dplyr::desc(importancia))
          
          list(
            modelo       = modelo_final,
            df_model     = df_model,
            df_test      = df_test_out,
            pred_test    = pred_test,
            resid_test   = resid_test,
            imp_df       = imp_df,
            vars         = vars,
            rmse         = rmse_global,
            mae          = mae_global,
            r2           = r2_global,
            oob_rmse     = sqrt(modelo_final$prediction.error),
            cv_df        = cv_df,
            modo         = modo,
            best_mtry    = best_mtry,
            best_nodesize = best_nodesize,
            tune_df      = tune_df,
            n_total      = n,
            bloques_vec  = bloques_vec
          )
          
        }, error = function(e) {
          shiny::showNotification(
            paste("Error en RF:", e$message), type = "error", duration = 12
          )
          NULL
        })
      })
    })
    
    # ── KPI cards ──────────────────────────────────────────────────────────
    output$kpi_rmse <- renderUI({
      rf <- rf_result()
      if (is.null(rf)) return(tags$div(
        class = "metric-card",
        tags$p("Ejecuta el modelo primero.",
               style = "color:#888;font-family:'Inter',sans-serif;")
      ))
      etiqueta <- if (rf$modo == "spatial_cv")
        paste0("RMSE medio — ", rf$n_total, " mun. / Spatial CV")
      else paste0("RMSE — test set aleatorio")
      kpi_card(paste0(round(rf$rmse, 2), " pp"), etiqueta,
               color = "#d6604d", icon = "📉")
    })
    
    output$kpi_mae <- renderUI({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      kpi_card(paste0(round(rf$mae, 2), " pp"), "MAE — Error absoluto medio",
               color = "#f4a261", icon = "📏")
    })
    
    output$kpi_r2 <- renderUI({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      r2_col <- if (rf$r2 >= 0.7) "#4dac26" else if (rf$r2 >= 0.5) "#f4a261" else "#d6604d"
      kpi_card(round(rf$r2, 3),
               paste0("R² | mtry=", rf$best_mtry,
                      " · nodesize=", rf$best_nodesize),
               color = r2_col, icon = "🎯")
    })
    
    output$kpi_oob <- renderUI({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      kpi_card(paste0(round(rf$oob_rmse, 2), " pp"),
               paste0("RMSE OOB — modelo final (", rf$modelo$num.trees, " árboles)"),
               color = "#2166ac", icon = "🌲")
    })
    
    # ── Panel tuning ────────────────────────────────────────────────────────
    output$panel_tuning <- renderUI({
      rf <- rf_result()
      if (is.null(rf) || is.null(rf$tune_df)) {
        return(tags$div(
          class = "metric-card",
          style = "border-left-color:#888;",
          tags$p("Activa 'Tuning automático' y entrena para ver el heatmap de OOB.",
                 style = "font-family:'Inter',sans-serif;color:#555;margin:0;")
        ))
      }
      plotly::plotlyOutput(session$ns("plot_tuning"), height = "320px")
    })
    
    output$plot_tuning <- plotly::renderPlotly({
      rf <- rf_result(); req(!is.null(rf), !is.null(rf$tune_df))
      
      td <- rf$tune_df |>
        dplyr::mutate(
          mtry     = factor(paste0("mtry=", mtry)),
          nodesize = factor(paste0("ns=",   nodesize))
        )
      
      p <- ggplot2::ggplot(
        td,
        ggplot2::aes(
          x    = nodesize, y = mtry,
          fill = oob_rmse,
          text = paste0("mtry=", gsub("mtry=","",mtry),
                        " · ns=", gsub("ns=","",nodesize),
                        "\nOOB RMSE: ", round(oob_rmse, 3))
        )
      ) +
        ggplot2::geom_tile(color = "white", linewidth = 0.8) +
        ggplot2::geom_text(
          ggplot2::aes(label = round(oob_rmse, 2)),
          size = 3.5, color = "black"
        ) +
        ggplot2::scale_fill_gradient(
          low = "#a6d96a", high = "#d7191c", name = "OOB RMSE"
        ) +
        ggplot2::labs(
          x     = "min.node.size",
          y     = "mtry",
          title = paste0("Tuning OOB — mejor: mtry=", rf$best_mtry,
                         " · nodesize=", rf$best_nodesize)
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = "text") |>
        plotly::layout(showlegend = FALSE)
    })
    
    # ── Importancia permutacional ───────────────────────────────────────────
    output$plot_importance <- plotly::renderPlotly({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      
      p <- ggplot2::ggplot(
        rf$imp_df,
        ggplot2::aes(
          x    = stats::reorder(variable, importancia),
          y    = importancia,
          fill = importancia,
          text = paste0(variable, ": ", round(importancia, 3))
        )
      ) +
        ggplot2::geom_col(show.legend = FALSE, alpha = 0.9) +
        ggplot2::scale_fill_gradient(low = "#74add1", high = cfg$colors$secondary) +
        ggplot2::coord_flip() +
        ggplot2::labs(
          x     = "",
          y     = "Importancia permutacional",
          title = "Importancia de variables — RF"
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = "text") |>
        plotly::layout(showlegend = FALSE)
    })
    
    # ── Predicho vs Observado ───────────────────────────────────────────────
    output$plot_pred_obs <- plotly::renderPlotly({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      
      # En CV espacial usamos todos los municipios (predicciones OOB de CV)
      obs_vec  <- rf$df_test$pct_acueducto
      pred_vec <- rf$pred_test
      mpio_vec <- rf$df_test$MPIO_CNMBR
      
      # Filtrar NAs (puede haber si algún fold falló)
      ok_idx <- !is.na(pred_vec) & !is.na(obs_vec)
      df_plot <- data.frame(
        obs  = obs_vec[ok_idx],
        pred = pred_vec[ok_idx],
        mpio = mpio_vec[ok_idx]
      )
      
      p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = obs, y = pred, text = mpio)) +
        ggplot2::geom_abline(slope=1, intercept=0,
                             color="grey60", linetype="dashed", linewidth=0.9) +
        ggplot2::geom_point(color = cfg$colors$primary, alpha = 0.55, size = 1.8) +
        ggplot2::geom_smooth(method="lm", se=FALSE,
                             color=cfg$colors$danger, linewidth=1) +
        ggplot2::coord_fixed(ratio=1, xlim=c(0,100), ylim=c(0,100)) +
        ggplot2::labs(
          x = "Observado (%)", y = "Predicho (%)",
          title = paste0("Predicho vs Observado — R²=", round(rf$r2, 3),
                         " | ", if (rf$modo=="spatial_cv") "Spatial CV" else "Test set")
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = c("text","x","y"))
    })
    
    # ── Histograma residuos ─────────────────────────────────────────────────
    output$plot_resid_hist <- plotly::renderPlotly({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      
      resid_ok <- rf$resid_test[!is.na(rf$resid_test)]
      p <- ggplot2::ggplot(data.frame(r = resid_ok), ggplot2::aes(x = r)) +
        ggplot2::geom_histogram(bins=25, fill=cfg$colors$primary,
                                color="white", alpha=0.85) +
        ggplot2::geom_vline(xintercept=0, color=cfg$colors$danger,
                            linetype="dashed", linewidth=0.9) +
        ggplot2::labs(x="Residuo (obs − pred)", y="Municipios",
                      title="Distribución de residuos") +
        tema_gg
      plotly::ggplotly(p)
    })
    
    # ── Residuos vs Predichos ───────────────────────────────────────────────
    output$plot_resid_pred <- plotly::renderPlotly({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      
      ok_idx <- !is.na(rf$pred_test) & !is.na(rf$resid_test)
      df_rp  <- data.frame(
        pred  = rf$pred_test[ok_idx],
        resid = rf$resid_test[ok_idx],
        mpio  = rf$df_test$MPIO_CNMBR[ok_idx]
      )
      p <- ggplot2::ggplot(df_rp, ggplot2::aes(x=pred, y=resid, text=mpio)) +
        ggplot2::geom_hline(yintercept=0, color="grey60",
                            linetype="dashed", linewidth=0.9) +
        ggplot2::geom_point(color=cfg$colors$warning, alpha=0.6, size=1.8) +
        ggplot2::geom_smooth(method="loess", se=TRUE,
                             color=cfg$colors$danger, fill="grey85", linewidth=1) +
        ggplot2::labs(x="Predicho (%)", y="Residuo",
                      title="Residuos vs Predichos") +
        tema_gg
      plotly::ggplotly(p, tooltip=c("text","x","y"))
    })
    
    # ── Spatial CV: RMSE por fold ───────────────────────────────────────────
    output$plot_cv_folds <- plotly::renderPlotly({
      rf <- rf_result()
      if (is.null(rf) || is.null(rf$cv_df)) {
        return(plotly::plot_ly() |>
                 plotly::add_annotations(
                   text = "Selecciona 'Spatial Block CV' y entrena para ver los folds.",
                   x = 0.5, y = 0.5, showarrow = FALSE,
                   font = list(size = 13, color = "grey60")
                 ) |>
                 plotly::layout(xaxis=list(visible=FALSE), yaxis=list(visible=FALSE)))
      }
      
      cv <- rf$cv_df
      media_rmse <- mean(cv$rmse)
      
      p <- ggplot2::ggplot(
        cv,
        ggplot2::aes(
          x    = factor(fold),
          y    = rmse,
          fill = rmse,
          text = paste0(
            "Fold ", fold, "\nRMSE: ", round(rmse, 2),
            " pp\nMAE: ", round(mae, 2),
            " pp\nR²: ", round(r2, 3),
            "\nn = ", n_test
          )
        )
      ) +
        ggplot2::geom_col(alpha = 0.88, show.legend = FALSE) +
        ggplot2::geom_hline(
          yintercept = media_rmse,
          color = cfg$colors$danger, linetype = "dashed", linewidth = 0.9
        ) +
        ggplot2::scale_fill_gradient(low = "#a6d96a", high = "#d7191c") +
        ggplot2::labs(
          x     = "Bloque espacial (fold)",
          y     = "RMSE (pp)",
          title = paste0("RMSE por fold espacial — Media: ",
                         round(media_rmse, 2), " pp")
        ) +
        tema_gg
      plotly::ggplotly(p, tooltip = "text") |>
        plotly::layout(showlegend = FALSE)
    })
    
    # ── Mapa de bloques espaciales ──────────────────────────────────────────
    output$mapa_bloques <- leaflet::renderLeaflet({
      rf <- rf_result()
      if (is.null(rf) || all(is.na(rf$bloques_vec))) {
        return(
          leaflet::leaflet() |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
            leaflet::addControl(
              "<b style='color:#888'>Spatial CV no activo</b>",
              position = "topright"
            ) |>
            leaflet::setView(lng=cfg$mapa$lon, lat=cfg$mapa$lat, zoom=cfg$mapa$zoom)
        )
      }
      
      df_bl <- rf$df_model |>
        dplyr::mutate(bloque = factor(fold))
      
      pal_bl <- leaflet::colorFactor(
        palette = RColorBrewer::brewer.pal(
          max(3, length(unique(df_bl$bloque))), "Set1"
        )[seq_len(length(unique(df_bl$bloque)))],
        domain = levels(df_bl$bloque)
      )
      
      leaflet::leaflet(df_bl) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 4,
          color = "white", weight = 0.4,
          fillColor   = ~pal_bl(bloque),
          fillOpacity = 0.85,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>Bloque: <b>", bloque, "</b>"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_bl, values = ~bloque,
          title = "Bloque CV", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
    # ── Mapa predicción ─────────────────────────────────────────────────────
    output$mapa_pred_rf <- leaflet::renderLeaflet({
      rf <- rf_result()
      if (is.null(rf)) {
        return(leaflet::leaflet() |>
                 leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
                 leaflet::addControl(
                   "<b style='color:#d6604d'>Entrena el modelo primero</b>",
                   position = "topright"
                 ) |>
                 leaflet::setView(lng=cfg$mapa$lon, lat=cfg$mapa$lat, zoom=cfg$mapa$zoom))
      }
      
      df_map <- rf$df_model |>
        dplyr::select(MPIO_CNMBR, DPTO_CNMBR, lon, lat,
                      pct_acueducto, pred_rf)
      
      pal_rf <- leaflet::colorNumeric(
        rev(RColorBrewer::brewer.pal(11, "RdYlBu")),
        domain = c(0, 100), na.color = "transparent"
      )
      
      leaflet::leaflet(df_map) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 5,
          color = "white", weight = 0.5,
          fillColor   = ~pal_rf(pred_rf), fillOpacity = 0.85,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Depto: ", DPTO_CNMBR, "<br>",
            "Observado: <b>", round(pct_acueducto, 1), "%</b><br>",
            "RF predicho: <b>", round(pred_rf, 1), "%</b>"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_rf, values = ~pred_rf,
          title = "RF predicho (%)", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
    # ── Mapa residuos ───────────────────────────────────────────────────────
    output$mapa_resid_rf <- leaflet::renderLeaflet({
      rf <- rf_result()
      if (is.null(rf)) {
        return(leaflet::leaflet() |>
                 leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
                 leaflet::addControl(
                   "<b style='color:#d6604d'>Entrena el modelo primero</b>",
                   position = "topright"
                 ) |>
                 leaflet::setView(lng=cfg$mapa$lon, lat=cfg$mapa$lat, zoom=cfg$mapa$zoom))
      }
      
      df_map  <- rf$df_model
      lim_res <- max(abs(df_map$resid_rf), na.rm = TRUE)
      pal_res <- leaflet::colorNumeric(
        grDevices::colorRampPalette(
          c(cfg$colors$danger, "white", cfg$colors$primary)
        )(200),
        domain = c(-lim_res, lim_res), na.color = "transparent"
      )
      
      leaflet::leaflet(df_map) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = 5,
          color = "white", weight = 0.5,
          fillColor   = ~pal_res(resid_rf), fillOpacity = 0.85,
          popup = ~paste0(
            "<b>", MPIO_CNMBR, "</b><br>",
            "Residuo: <b>", round(resid_rf, 1), " pp</b><br>",
            "Obs: ", round(pct_acueducto, 1), "% | Pred: ",
            round(pred_rf, 1), "%"
          )
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal_res, values = ~resid_rf,
          title = "Residuo RF (pp)", opacity = 0.9
        ) |>
        leaflet::setView(
          lng = cfg$mapa$lon, lat = cfg$mapa$lat, zoom = cfg$mapa$zoom
        )
    })
    
    # ── Tabla ────────────────────────────────────────────────────────────────
    output$tabla_pred <- DT::renderDataTable({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      
      tab <- rf$df_model |>
        dplyr::select(
          DPTO_CNMBR, MPIO_CNMBR,
          pct_acueducto, pred_rf, resid_rf, fold
        ) |>
        dplyr::mutate(
          dplyr::across(c(pct_acueducto, pred_rf, resid_rf), ~round(.x, 2)),
          fold = ifelse(is.na(fold), "—", paste0("Bloque ", fold))
        ) |>
        dplyr::rename(
          Departamento      = DPTO_CNMBR,
          Municipio         = MPIO_CNMBR,
          `Observado (%)`   = pct_acueducto,
          `Predicho RF (%)` = pred_rf,
          `Residuo (pp)`    = resid_rf,
          `Fold CV`         = fold
        ) |>
        dplyr::arrange(dplyr::desc(abs(`Residuo (pp)`)))
      
      DT::datatable(
        tab,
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
          "Predicho RF (%)",
          background         = DT::styleColorBar(c(0, 100), "#74add1"),
          backgroundSize     = "98% 60%",
          backgroundRepeat   = "no-repeat",
          backgroundPosition = "center"
        ) |>
        DT::formatStyle(
          "Residuo (pp)",
          color = DT::styleInterval(c(-10, 0, 10),
                                    c("#d6604d","#f4a261","#555","#f4a261"))
        )
    })
    
    # ── Exponer predicciones para mod_priorizacion ──────────────────────────
    return(reactive({
      rf <- rf_result(); if (is.null(rf)) return(NULL)
      rf$df_model |>
        dplyr::select(MPIO_CNMBR, DPTO_CNMBR, lon, lat,
                      pct_acueducto, pred_rf)
    }))
  })
}