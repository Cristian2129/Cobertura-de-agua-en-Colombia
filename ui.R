# ══════════════════════════════════════════════════════════════════════════════
#  ui.R — Ensamblado de la interfaz
#  Cada pestaña invoca el UI de su módulo. La lógica vive en los módulos.
# ══════════════════════════════════════════════════════════════════════════════

ui <- bslib::page_navbar(
  title = tags$span(
    style = "font-family:'Poppins',sans-serif;font-weight:700;
             font-size:1.1em;color:white;letter-spacing:0.02em;",
    "💧 Acueducto Colombia"
  ),
  theme = bslib::bs_theme(
    version   = 5,
    bootswatch = "flatly",
    primary   = "#2166ac",
    base_font = bslib::font_google("Inter"),
    heading_font = bslib::font_google("Poppins")
  ),
  bg       = "#1a2e4a",
  inverse  = TRUE,
  fillable = FALSE,
  collapsible = TRUE,

  # ── CSS global ─────────────────────────────────────────────────────────
  header = css_global,

  # ── 0. Home ─────────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "🏠 Inicio",
    value = "home",
    fluidPage(
      br(),
      tags$div(
        class = "page-title-center",
        tags$h2(
          "Observatorio de Cobertura de Acueducto",
          style = "font-family:'Poppins',sans-serif;font-weight:800;
                   color:#1a2e4a;"
        ),
        tags$p(
          "Dashboard de análisis espacial para la priorización territorial
           del servicio de acueducto en Colombia.",
          style = "font-family:'Inter',sans-serif;color:#555;font-size:1.05em;"
        )
      ),
      tags$hr(class = "divider"),

      # KPIs principales
      fluidRow(
        column(3, kpi_card(
          valor = stats_key$n_mpios,
          label = "Municipios analizados",
          color = "#2166ac", icon = "🗺️"
        )),
        column(3, kpi_card(
          valor = paste0(stats_key$media, "%"),
          label = "Cobertura media nacional",
          color = "#4dac26", icon = "💧"
        )),
        column(3, kpi_card(
          valor = stats_key$criticos,
          label = paste0("Municipios críticos (< ", cfg$kpi$umbral_critico, "%)"),
          color = "#d6604d", icon = "🚨"
        )),
        column(3, kpi_card(
          valor = stats_key$buenos,
          label = paste0("Con cobertura > ", cfg$kpi$umbral_bueno, "%"),
          color = "#f4a261", icon = "✅"
        ))
      ),
      br(),

      # Descripción de módulos
      fluidRow(
        column(4,
          tags$div(
            class = "metric-card card-azul",
            tags$h5("📊 Análisis Exploratorio"),
            tags$p(
              "Distribución de cobertura, correlaciones entre variables,
               mapa interactivo y tabla de datos.",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        ),
        column(4,
          tags$div(
            class = "metric-card card-azul",
            tags$h5("🔗 Autocorrelación Espacial"),
            tags$p(
              "Test global de Moran's I, diagrama de dispersión y
               clusters LISA (HH, LL, HL, LH).",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        ),
        column(4,
          tags$div(
            class = "metric-card card-azul",
            tags$h5("🌐 Kriging"),
            tags$p(
              "Interpolación espacial Ordinaria y Universal con variograma
               ajustable y mapas de predicción e incertidumbre.",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        )
      ),
      fluidRow(
        column(4,
          tags$div(
            class = "metric-card card-verde",
            tags$h5("🌲 Random Forest"),
            tags$p(
              "Modelo predictivo espacial con importancia de variables,
               métricas de evaluación y predicción sobre todos los municipios.",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        ),
        column(4,
          tags$div(
            class = "metric-card card-rojo",
            tags$h5("🎯 Priorización Territorial"),
            tags$p(
              "Score multidimensional, municipios críticos, comparación
               RF vs observado y tabla priorizada.",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        ),
        column(4,
          tags$div(
            class = "metric-card",
            style = "border-left-color:#555;",
            tags$h5("ℹ️ Acerca del proyecto"),
            tags$p(
              tags$b("Dataset: "), stats_key$n_mpios, " municipios · ",
              stats_key$n_deptos, " departamentos.", tags$br(),
              tags$b("Cobertura:"), " mín ", stats_key$min_cob,
              "% — máx ", stats_key$max_cob, "% — mediana ",
              stats_key$mediana, "%.",
              style = "font-family:'Inter',sans-serif;font-size:0.9em;color:#555;"
            )
          )
        )
      ),
      br()
    )
  ),

  # ── 1. EDA ───────────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "📊 EDA",
    value = "eda",
    mod_eda_ui("eda")
  ),

  # ── 2. Autocorrelación ───────────────────────────────────────────────────
  bslib::nav_panel(
    title = "🔗 Autocorrelación",
    value = "autocorr",
    mod_autocorr_ui("autocorr")
  ),

  # ── 3. Kriging ───────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "🌐 Kriging",
    value = "kriging",
    mod_kriging_ui("kriging")
  ),

  # ── 4. Random Forest ─────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "🌲 Random Forest",
    value = "rf",
    mod_rf_ui("rf")
  ),

  # ── 5. Priorización ──────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "🎯 Priorización",
    value = "prio",
    mod_priorizacion_ui("prio")
  ),

  # ── Footer ───────────────────────────────────────────────────────────────
  footer = tags$div(
    style = "background:#1a2e4a;color:#aaa;text-align:center;
             padding:10px;font-family:'Inter',sans-serif;font-size:0.78em;",
    "Observatorio de Acueducto Colombia · Análisis espacial con R + Shiny"
  )
)
