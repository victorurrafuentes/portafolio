# Backtest de la regla de estado sobre los meses posteriores al entrenamiento (M13 a M21).
# Ejecutar desde la carpeta app/:   Rscript ../pruebas/backtest_reglas.R
# Escribe ../data/backtest_reglas.csv
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
source("R/calculos.R"); source("R/reglas.R")
umb <- cargar_umbrales("config/umbrales.yml")
d <- leer_datos("data")
d$challengers <- readr::read_csv("data/seguimiento_challengers.csv", show_col_types = FALSE)
psi <- psi_por_mes(d$estab); met <- metricas_por_mes(d$modelo)

res <- lapply(13:21, function(m) {
  r <- evaluar_cierre(d, psi, met, m, umb)
  tibble(
    mes_idx = m, periodo = ifelse(m <= 15, "VALIDACION", "SEGUIMIENTO"),
    psi_max = round(r$estado$psi_max, 4), variable = r$estado$variable,
    n_vars_sobre_aviso = r$estado$n_vars_aviso,
    caida_gini = round(r$estado$caida_gini, 4),
    estado = etiqueta_nivel(r$estado$nivel), alertas_seguidas = r$alertas_seguidas,
    recomendacion = r$codigo, calidad_ok = r$calidad$ok
  )
})
out <- bind_rows(res)
print(as.data.frame(out), row.names = FALSE)
readr::write_csv(out, "../data/backtest_reglas.csv")

falsas <- sum(out$periodo == "VALIDACION" & out$estado != "Estable")
cat("\nAlertas en validacion (M13 a M15, sin drift):", falsas, "\n")
primer_aviso <- min(out$mes_idx[out$estado != "Estable"])
cat("Primer mes fuera de 'Estable': M", primer_aviso, "\n", sep = "")
