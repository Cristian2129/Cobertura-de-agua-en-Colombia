# Observatorio de Cobertura de Acueducto — Colombia

Colombia enfrenta una brecha significativa en acceso al agua potable: mientras los municipios urbanos superan el 90% de cobertura, muchos territorios rurales y periféricos no alcanzan el 40%. Este dashboard permite explorar esa heterogeneidad espacial, identificar los municipios con mayor rezago y estimar coberturas donde los datos son escasos o inexistentes.

La herramienta combina análisis exploratorio, métodos geoestadísticos (Kriging) y aprendizaje automático (Random Forest) para producir una priorización territorial basada en múltiples dimensiones: cobertura de acueducto, pobreza multidimensional (IPM), calidad del agua (IRCA) y saneamiento.

Construido con R + Shiny.

---

## Módulos

| Módulo | Descripción |
|---|---|
| Inicio | KPIs nacionales: cobertura media, municipios críticos y con buena cobertura |
| EDA | Distribución de cobertura, correlaciones entre variables, mapa interactivo y tabla |
| Autocorrelación espacial | Test global de Moran's I, diagrama de dispersión y clusters LISA (HH, LL, HL, LH) |
| Kriging | Variograma empírico, Kriging Ordinario y Universal, validación cruzada 10-fold |
| Random Forest | Spatial Block CV, tuning automático OOB, importancia permutacional, mapas de predicción |
| Priorizacion territorial | Score multidimensional, top 15 municipios críticos y comparación RF vs observado |

---

## Dataset

1 121 municipios y 33 departamentos. Variables principales:

| Variable | Descripción |
|---|---|
| `pct_acueducto` | Cobertura de acueducto (%) — variable objetivo |
| `pct_alcantarillado` | Cobertura de alcantarillado (%) |
| `pct_energia` | Cobertura de energía eléctrica (%) |
| `IPM` | Índice de Pobreza Multidimensional |
| `IRCA` | Índice de Riesgo de Calidad del Agua |
| `altitud` | Altitud media del municipio (m.s.n.m.) |

---

## Datos

Los archivos de datos **no están incluidos en el repositorio** porque superan el límite de tamaño de GitHub. Hay que generarlos localmente siguiendo estos tres pasos antes de correr la app.

**Paso 1 — Descarga el shapefile municipal**

- Archivo: `MGN_MPIO_POLITICO.shp` (junto con `.dbf`, `.prj`, `.shx`)
- Fuente: [DANE Geoportal](https://geoportal.dane.gov.co) → Marco Geoestadístico Nacional
- Coloca los cuatro archivos en la carpeta `data/` del proyecto

**Paso 2 — Descarga el archivo IRCA**

- Archivo: `Calidad_del_Agua_...csv` (el nombre puede variar según la descarga)
- Fuente: [SIVICAP — INS](https://www.ins.gov.co/sivicap) o el portal de datos abiertos del gobierno
- Colócalo también en la carpeta `data/`

**Paso 3 — Genera los datos procesados**

Con ambos archivos en `data/`, ejecuta desde R:

```r
source("data/extraer_datos.R")
```

Esto produce `data/data_acueducto_final.gpkg` y `data/data_acueducto_final.csv`, que son los únicos archivos que necesita la app para funcionar.

---
## Estructura del proyecto

```
agua_app/
├── app.R            # punto de entrada
├── global.R         # paquetes, módulos y datos (se ejecuta una sola vez)
├── config.R         # parámetros centralizados: umbrales, rutas, colores
├── ui.R / server.R
├── R/
│   ├── data_prep.R
│   ├── palettes.R
│   ├── ui_helpers.R
│   ├── mod_eda.R
│   ├── mod_autocorr.R
│   ├── mod_kriging.R
│   ├── mod_rf.R
│   └── mod_priorizacion.R
└── data/
    ├── extraer_datos.R                                  # script de extracción
    ├── Calidad_del_Agua_...csv                          # IRCA — incluido
    ├── MGN_MPIO_POLITICO.shp                            # descarga manual
    ├── data_acueducto_final.gpkg                        # generado — no incluido
    └── data_acueducto_final.csv                         # generado — no incluido
```

---

## Requisitos y uso

R >= 4.2. Los paquetes se instalan automáticamente al iniciar la app si no están presentes. Paquetes principales: `shiny`, `bslib`, `sf`, `spdep`, `gstat`, `ranger`, `leaflet`, `ggplot2`, `plotly`, `DT`.

```r
shiny::runApp("agua_app")
```