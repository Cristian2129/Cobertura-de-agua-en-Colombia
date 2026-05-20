# ══════════════════════════════════════════════════════════════════════════════
#  R/ui_helpers.R — Componentes UI reutilizables y CSS global
# ══════════════════════════════════════════════════════════════════════════════

# ── KPI card ──────────────────────────────────────────────────────────────────
kpi_card <- function(valor, label, color = "#2166ac", icon = "💧") {
  tags$div(
    style = paste0(
      "background:", color, ";color:white;border-radius:14px;",
      "padding:18px 12px;text-align:center;min-height:120px;",
      "display:flex;flex-direction:column;justify-content:center;",
      "box-shadow:0 4px 12px rgba(0,0,0,0.12);",
      "font-family:'Inter',sans-serif;"
    ),
    tags$div(style = "font-size:1.8em;line-height:1;", icon),
    tags$div(
      style = "font-size:1.65em;font-weight:800;line-height:1.15;margin-top:6px;
               font-family:'Poppins',sans-serif;", valor
    ),
    tags$div(
      style = "font-size:0.78em;opacity:0.92;margin-top:6px;line-height:1.3;
               font-family:'Inter',sans-serif;", label
    )
  )
}

# ── Encabezado de sección numerado ────────────────────────────────────────────
section_header <- function(num, titulo, subtitulo = NULL) {
  tags$div(
    style = "margin:32px 0 16px 0;border-top:3px solid #2166ac;padding-top:14px;",
    tags$div(
      style = "display:flex;align-items:center;gap:12px;",
      tags$span(
        style = paste0(
          "background:#2166ac;color:white;border-radius:50%;",
          "width:36px;height:36px;display:inline-flex;",
          "align-items:center;justify-content:center;",
          "font-weight:700;font-size:1em;font-family:'Poppins',sans-serif;",
          "flex-shrink:0;"
        ),
        num
      ),
      tags$div(
        tags$h4(titulo,
                style = "margin:0;color:#1a2e4a;font-family:'Poppins',sans-serif;
                         font-weight:700;font-size:1.1em;"),
        if (!is.null(subtitulo))
          tags$p(subtitulo,
                 style = "margin:0;color:#666;font-size:0.85em;
                          font-family:'Inter',sans-serif;")
      )
    )
  )
}

# ── Título de página centrado ─────────────────────────────────────────────────
page_title <- function(titulo, subtitulo = NULL) {
  tags$div(
    class = "page-title-center",
    tags$h3(titulo),
    if (!is.null(subtitulo))
      tags$p(subtitulo, style = "font-family:'Inter',sans-serif;")
  )
}

# ── CSS global ────────────────────────────────────────────────────────────────
css_global <- tags$style(HTML("
  @import url('https://fonts.googleapis.com/css2?family=Poppins:wght@400;500;600;700;800&family=Inter:wght@300;400;500;600&display=swap');

  body, p, li, td, th, label, .form-control {
    font-family: 'Inter', sans-serif !important;
  }
  h1, h2, h3, h4, h5, h6, .navbar-brand, .nav-link {
    font-family: 'Poppins', sans-serif !important;
  }
  .navbar { box-shadow: 0 2px 10px rgba(0,0,0,0.15); }

  .page-title-center { text-align:center; padding:24px 0 8px 0; }

  .metric-card {
    background:#fff; border-radius:12px; padding:18px 20px;
    box-shadow:0 2px 10px rgba(0,0,0,0.08);
    border-left:4px solid #2166ac; margin-bottom:16px;
  }
  .metric-card h5 {
    font-family:'Poppins',sans-serif; font-weight:700;
    color:#1a2e4a; margin-bottom:4px;
  }
  .card-azul  { border-left-color: #2166ac; }
  .card-verde { border-left-color: #4dac26; }
  .card-rojo  { border-left-color: #d6604d; }

  .divider { border:none; border-top:1px solid #e0e8f0; margin:16px 0; }

  .pred-tag {
    display:inline-block; background:#2166ac; color:white;
    border-radius:6px; padding:4px 10px; margin:3px;
    font-size:0.82em; font-weight:500;
  }
"))
