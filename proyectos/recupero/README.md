# Seguimiento de recupero de cartera castigada

Demo de un flujo de modelamiento y seguimiento: un modelo de probabilidad de pago a 90 días entrenado en BigQuery ML, y un panel en R Shiny para monitorearlo mes a mes y decidir cuándo reentrenar.

> **Todos los datos son simulados.** No provienen de ninguna cartera, empresa ni modelo real. Los nombres de proyecto, dataset, tablas y variables son ficticios.

## Qué muestra

| Pieza | Carpeta | Qué es |
|---|---|---|
| Modelo en BQML | `sql/01`, `sql/02` | SQL de referencia: entrenamiento de un Random Forest con búsqueda de hiperparámetros y scoring mensual idempotente que guarda la versión del modelo. |
| Gobierno del modelo | `sql/03` a `sql/05` | SQL de referencia: data quality checks previos al scoring, monitoreo mensual (PSI y Gini) con `model_version`, y registro de versiones. |
| Generador de datos | `generador/` | Simulador con semilla fija (Python) que produce las tablas del panel. Mismo código, mismas cifras. |
| Reglas de estado | `app/R/reglas.R`, `app/config/umbrales.yml` | Las reglas de alerta y recomendación como código, con los umbrales en un solo archivo. Se explican en `docs/reglas_de_estado.md`. |
| Panel de seguimiento | `app/` | App Shiny de cuatro pestañas sobre datos simulados. |
| Datos simulados | `data/` | Tablas agregadas que alimentan el panel, con su diccionario. |
| Pruebas | `pruebas/` | Pruebas de las reglas, backtest de la regla sobre M13–M21 y script de la capa de cálculo. |

## Enfoque del modelo

- **Objetivo:** que una cuenta castigada pague en los 90 días siguientes (`pago_a_90_dias`).
- **Salida:** `prob_pago_90d`, ordenada en veintiles para priorizar la gestión.
- **Variables:** diez variables anonimizadas por familia: historial de pagos (`pag_*`), morosidad (`mor_*`) e información externa (`ext_*`).
- **Periodos:** M01–M12 entrenamiento, M13–M15 validación, M16–M21 seguimiento.
- **Cartera simulada:** 40.000 cuentas por mes durante 21 meses.

## Qué mide el panel

El panel trabaja sobre un **cierre de seguimiento** (M16 a M21). Cada pestaña muestra solo lo que se conoce en ese cierre:

1. **Pagos y recupero:** tasa de pago y monto recuperado por veintil, contra el promedio mensual del periodo de entrenamiento. El pago se mide a 90 días, así que los últimos meses están incompletos y se muestran marcados como tales.
2. **Estabilidad de variables:** PSI por variable y mes (umbrales 0,10 y 0,25), disponible apenas se puntúa el mes.
3. **Indicadores del modelo:** AUC, Gini y KS mensuales, e IV y KS por variable. Solo meses con 90 días completos.
4. **Alertas y decisión:** estado del modelo, recomendación de reentrenar, data quality checks, challengers y registro de versiones. Se puede aprobar un challenger aunque no cumpla las reglas; el panel muestra cuáles incumple y lo registra como excepción.

En los datos simulados se introdujo drift en algunas variables desde M16 y una pérdida gradual de poder predictivo, para que el panel tenga algo que detectar.

## Cómo ejecutarlo

Requiere R 4.1 o superior y los paquetes `shiny`, `bslib`, `dplyr`, `tidyr`, `readr`, `tibble`, `plotly`, `DT`, `scales` y `yaml`.

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr", "tibble", "plotly", "DT", "scales", "yaml"))
setwd("app")
shiny::runApp()
```

El panel carga su tipografía desde Google Fonts; sin conexión usa una tipografía del sistema.

### Pruebas y backtest (desde la carpeta `app/`)

```r
source("../pruebas/probar_reglas.R")
source("../pruebas/backtest_reglas.R")
```

### Regenerar los datos

Requiere Python 3.10 o superior con `numpy`, `pandas` y `scikit-learn`. Desde la carpeta `generador/`:

```
python generar_datos.py
python generar_challengers.py
```

`generar_datos.py` tarda un par de minutos y `generar_challengers.py` varios más. Con la misma semilla se obtienen exactamente los mismos archivos. Las tablas por cuenta no se guardan: se regeneran con estos scripts.

## Alcance

El SQL es de referencia y no puede reproducirse sin un proyecto de BigQuery propio. Lo reproducible es el panel, las reglas y las pruebas: con los datos simulados de `data/` corren de punta a punta.
