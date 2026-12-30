# Pobreza monetaria y acceso a servicios básicos en Cusco (ENAHO 2024)

Proyecto de Análisis de Datos Económicos, Facultad de Economía, UNSAAC, 2026-II.

Autores: Joham Kaleb Ccopa Carrasco, Jesus Mosiah Bornas Pinto, Dirceo Eliud Zegarra Corimanya.

## Estructura

| Carpeta | Contenido |
|---|---|
| `datos_raw/` | Datos originales. La serie `ipc_cusco.csv` se descarga aquí al compilar |
| `datos_clean/` | `base_pobreza_cusco_2023.dta` (datos de 2024, pese al nombre) |
| `scripts/` | Código R extraído del reporte |
| `reportes/` | Reporte final (`fase3_...Rmd`) y entrega de la Fase 2 |
| `galeria/` | Gráficos exportados al compilar |

## Cómo reproducir

1. Abrir `proyecto_pobreza_cusco.Rproj` en RStudio.
2. Abrir `reportes/fase3_reporte_final_cusco.Rmd` y pulsar **Knit** (requiere internet la primera vez).

## Fuentes

INEI, ENAHO 2024 (módulos 100, 300 y Sumaria); IPC de Cusco vía BCRPData.
