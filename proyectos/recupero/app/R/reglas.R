# ============================================================================
# reglas.R
# Reglas de estado y recomendacion de reentrenamiento, como funciones puras:
# reciben tablas y umbrales, y devuelven valores. No usan Shiny.
# Los umbrales viven en config/umbrales.yml (ver docs/reglas_de_estado.md).
# ============================================================================

cargar_umbrales <- function(ruta = "config/umbrales.yml") yaml::read_yaml(ruta)

# ---- Niveles: 0 = Estable, 1 = Aviso, 2 = Alerta ---------------------------

nivel_psi  <- function(x, umb) ifelse(x >= umb$psi$alerta, 2L, ifelse(x >= umb$psi$aviso, 1L, 0L))
nivel_gini <- function(x, umb) ifelse(x >= umb$gini$alerta, 2L, ifelse(x >= umb$gini$aviso, 1L, 0L))
etiqueta_nivel <- function(n) c("Estable", "Aviso", "Alerta")[n + 1L]

# Ultimo mes con 90 dias completos al cierre m
mes_completo <- function(m, umb) m - umb$gini$rezago_meses

# ---- Gini ------------------------------------------------------------------

# Gini base: promedio del periodo de entrenamiento
gini_base <- function(met) mean(met$gini[met$periodo == "ENTRENAMIENTO"])

# Promedio movil del Gini hasta el mes `me`
gini_movil <- function(met, me, umb) {
  k <- umb$gini$ventana_meses
  mean(met$gini[met$mes_idx >= max(1, me - k + 1) & met$mes_idx <= me])
}

# Caida relativa frente a la base (positiva = el Gini bajo)
caida_gini <- function(met, m, umb) {
  1 - gini_movil(met, mes_completo(m, umb), umb) / gini_base(met)
}

# ---- Estado del mes --------------------------------------------------------

# psi: salida de psi_por_mes(); met: salida de metricas_por_mes()
estado_mes <- function(psi, met, m, umb) {
  p <- psi[psi$mes_idx == m, ]
  top <- p[which.max(p$psi), ]
  caida <- caida_gini(met, m, umb)
  lp <- nivel_psi(top$psi, umb)
  lg <- nivel_gini(caida, umb)
  list(m = m, psi_max = top$psi, variable = as.character(top$variable),
       n_vars_aviso = sum(p$psi >= umb$psi$aviso),
       caida_gini = caida, nivel_psi = lp, nivel_gini = lg, nivel = max(lp, lg))
}

# Meses seguidos en alerta que terminan en m (se cuentan desde el primer mes de seguimiento)
alertas_seguidas <- function(psi, met, m, umb) {
  k <- 0L
  if (m < umb$politica$primer_mes_seguimiento) return(k)
  for (i in seq.int(m, umb$politica$primer_mes_seguimiento, by = -1)) {
    if (estado_mes(psi, met, i, umb)$nivel == 2L) k <- k + 1L else break
  }
  k
}

# ---- Data quality checks ---------------------------------------------------

# estab: tabla de estabilidad (un registro por mes, variable y bin)
checks_calidad <- function(estab, modelo, m, umb) {
  vars <- unique(as.character(estab$variable))
  mes <- estab[estab$mes_idx == m, ]
  vol <- tapply(mes$n, as.character(mes$variable), sum)
  vol_base <- sum(estab$n[estab$mes_idx == 1 & estab$variable == vars[1]])

  base <- stats::aggregate(n ~ variable + bin, estab[estab$periodo == "ENTRENAMIENTO", ], sum)
  con_historia <- paste(base$variable[base$n > 0], base$bin[base$n > 0])
  sin_hist <- sum(mes$n[!(paste(mes$variable, mes$bin) %in% con_historia)])

  filas <- data.frame(
    check = c("Esquema y columnas", "Volumen del mes", "Bins sin historia", "Consistencia entre tablas"),
    ok = c(
      length(vol) == length(vars),
      length(unique(vol)) == 1 && abs(vol[[1]] / vol_base - 1) <= umb$calidad_datos$volumen_tolerancia,
      sin_hist / sum(mes$n) < umb$calidad_datos$bins_sin_historia_max,
      sum(modelo$total[modelo$mes_idx == m]) == vol[[1]]
    ),
    stringsAsFactors = FALSE
  )
  list(filas = filas, ok = all(filas$ok))
}

# ---- Challengers -----------------------------------------------------------

# PSI de cada variable en el mes m frente a la distribucion pooled de una ventana de referencia
psi_contra_ventana <- function(estab, variables, m, meses_ref, piso) {
  e <- estab[estab$variable %in% variables, ]
  ref <- stats::aggregate(n ~ variable + bin, e[e$mes_idx %in% meses_ref, ], sum)
  ref$b <- ave(ref$n, ref$variable, FUN = function(x) x / sum(x))
  act <- e[e$mes_idx == m, ]
  act$a <- ave(act$n, act$variable, FUN = function(x) x / sum(x))
  j <- merge(act[, c("variable", "bin", "a")], ref[, c("variable", "bin", "b")], by = c("variable", "bin"), all.x = TRUE)
  j$b[is.na(j$b)] <- 0
  j$aporte <- (pmax(j$a, piso) - pmax(j$b, piso)) * log(pmax(j$a, piso) / pmax(j$b, piso))
  tapply(j$aporte, as.character(j$variable), sum)
}

# Evalua los challengers de un cierre contra la regla.
# gch: tabla seguimiento_challengers.csv; g_champion: Gini del champion promedio en me-1 y me
evaluar_challengers <- function(estab, gch, met, m, umb) {
  me <- mes_completo(m, umb)
  cg <- mean(met$gini[met$mes_idx %in% c(me - 1, me)])
  vars_todas <- unique(as.character(estab$variable))
  filas <- lapply(names(umb$challengers), function(id) {
    d <- umb$challengers[[id]]
    vars <- setdiff(vars_todas, d$excluir)
    ref <- if (identical(d$ventana, "reciente")) seq.int(me - 13, me - 2) else seq.int(d$ventana[1], d$ventana[2])
    psi <- psi_contra_ventana(estab, vars, m, ref, umb$psi$piso)
    g <- gch$gini[gch$cierre_mes_idx == m & gch$challenger == id & gch$mes_idx %in% c(me - 1, me)]
    g <- mean(g)
    ok_gini <- g >= cg + umb$politica$mejora_minima_gini
    ok_psi  <- max(psi) < umb$politica$psi_maximo_challenger
    data.frame(id = id, n_variables = length(vars), gini = g, psi_max = max(psi),
               variable_psi_max = names(which.max(psi)), ok_gini = ok_gini, ok_psi = ok_psi,
               cumple = ok_gini && ok_psi, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, filas)
  attr(out, "gini_champion") <- cg
  out
}

# Challenger recomendado: el de mayor Gini entre los que cumplen
challenger_recomendado <- function(ev) {
  ok <- ev[ev$cumple, ]
  if (nrow(ok) == 0) NA_character_ else ok$id[which.max(ok$gini)]
}

# ---- Recomendacion ---------------------------------------------------------

# Devuelve un codigo y si la politica permite el cambio.
recomendar <- function(estado, seguidas, calidad_ok, recomendado, umb) {
  if (!calidad_ok)            return(list(codigo = "dq",      puede_cambiar = FALSE))
  if (estado$nivel == 0)      return(list(codigo = "ok",      puede_cambiar = FALSE))
  if (estado$nivel == 1)      return(list(codigo = "aviso",   puede_cambiar = FALSE))
  if (seguidas < umb$politica$meses_alerta_seguidos)
                              return(list(codigo = "primera", puede_cambiar = FALSE))
  if (!is.na(recomendado))    return(list(codigo = "cambio",  puede_cambiar = TRUE, recomendado = recomendado))
  list(codigo = "sin", puede_cambiar = FALSE)
}

# Evaluacion completa de un cierre
evaluar_cierre <- function(datos, psi, met, m, umb) {
  est <- estado_mes(psi, met, m, umb)
  k <- alertas_seguidas(psi, met, m, umb)
  dq <- checks_calidad(datos$estab, datos$modelo, m, umb)
  ev <- NULL; rec <- NA_character_
  if (m >= 19 && est$nivel >= 1) {
    ev <- evaluar_challengers(datos$estab, datos$challengers, met, m, umb)
    rec <- challenger_recomendado(ev)
  }
  c(list(estado = est, alertas_seguidas = k, calidad = dq, challengers = ev),
    recomendar(est, k, dq$ok, rec, umb))
}


# ---- Textos de la recomendacion --------------------------------------------

texto_recomendacion <- function(r, umb) {
  k <- r$alertas_seguidas
  switch(r$codigo,
    dq = list(titulo = "Revisar la fuente antes de decidir",
              porque = "Un data quality check falla: el cambio puede ser un problema técnico, no de la población."),
    ok = list(titulo = "No reentrenar", porque = "El modelo se mantiene dentro de los umbrales."),
    aviso = list(titulo = "No reentrenar todavía",
                 porque = "Hay señales tempranas. Conviene preparar challengers y volver a mirar en el próximo cierre."),
    primera = list(titulo = "Confirmar en el próximo cierre",
                   porque = paste0("Es el primer mes en alerta. La política pide ", umb$politica$meses_alerta_seguidos,
                                   " meses seguidos antes de recomendar el cambio; mientras tanto se preparan challengers.")),
    cambio = list(titulo = paste0("Reentrenar: se recomienda el Challenger ", r[["recomendado"]]),
                  porque = paste0("Lleva ", k, " meses seguidos en alerta y el Challenger ", r[["recomendado"]],
                                  " cumple la regla con el mayor Gini.")),
    sin = list(titulo = "Reentrenar: ningún challenger cumple la regla",
               porque = "Hay que probar otra ventana u otro conjunto de variables antes de cambiar.")
  )
}

# Reglas que incumpliria aprobar un challenger (vacio = cumple todas)
incumplimientos <- function(r, fila, umb) {
  out <- character()
  if (!isTRUE(r$puede_cambiar)) {
    out <- c(out, paste0("la política aún no recomienda cambiar (", tolower(texto_recomendacion(r, umb)$titulo), ")"))
  }
  if (!fila$ok_gini) {
    out <- c(out, paste0("no mejora el Gini del champion en al menos ",
                         format(umb$politica$mejora_minima_gini, decimal.mark = ",")))
  }
  if (!fila$ok_psi) {
    out <- c(out, paste0("PSI máximo ", format(round(fila$psi_max, 3), decimal.mark = ","), " en ",
                         fila$variable_psi_max, ", sobre ", formatC(umb$politica$psi_maximo_challenger, format = "f", digits = 2, decimal.mark = ",")))
  }
  out
}
