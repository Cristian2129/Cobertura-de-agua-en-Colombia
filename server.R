# ══════════════════════════════════════════════════════════════════════════════
#  server.R — Ensamblado del servidor
# ══════════════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {
  
  mod_eda_server(
    id        = "eda",
    df        = app_df,
    df_sf     = app_df_sf,
    pals      = pals,
    tema_gg   = tema_gg,
    stats_key = stats_key,
    cfg       = cfg
  )
  
  mod_autocorr_server(
    id      = "autocorr",
    df      = app_df,
    df_sf   = app_df_sf,
    pals    = pals,
    tema_gg = tema_gg,
    cfg     = cfg
  )
  
  mod_kriging_server(
    id      = "kriging",
    df_sf   = app_df_sf,
    tema_gg = tema_gg,
    cfg     = cfg,
    bbox    = bbox
  )
  
  rf_preds <- mod_rf_server(
    id      = "rf",
    df      = app_df,
    df_sf   = app_df_sf,
    tema_gg = tema_gg,
    cfg     = cfg
  )
  
  mod_priorizacion_server(
    id       = "prio",
    df       = app_df,
    df_sf    = app_df_sf,
    pals     = pals,
    tema_gg  = tema_gg,
    cfg      = cfg,
    rf_preds = rf_preds
  )
}