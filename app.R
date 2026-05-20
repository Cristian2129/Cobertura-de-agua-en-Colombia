# ══════════════════════════════════════════════════════════════════════════════
#  app.R — Punto de entrada
#  Solo ensambla ui y server. Toda la lógica vive en los módulos.
# ══════════════════════════════════════════════════════════════════════════════
source("global.R")
source("ui.R")
source("server.R")

shinyApp(ui = ui, server = server)
