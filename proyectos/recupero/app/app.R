# ============================================================================
# Seguimiento de recupero de cartera castigada (demo con datos simulados)
# Panel Shiny con cuatro pestanas, que dependen del cierre de seguimiento elegido:
#   1. Pagos y recupero por veintil (los ultimos meses pueden estar incompletos)
#   2. Estabilidad de variables (PSI, disponible al cierre)
#   3. Indicadores del modelo (ROC, Gini, KS, IV; solo meses con 90 dias completos)
#   4. Alertas y decision (estado, recomendacion, challengers, registro de versiones)
#
# Ejecutar desde esta carpeta:  shiny::runApp()
# Paquetes: shiny, bslib, dplyr, tidyr, readr, plotly, DT, scales
# ============================================================================

library(shiny)
library(dplyr)
library(plotly)
library(DT)

for (archivo in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(archivo, encoding = "UTF-8")

datos <- leer_datos("data")
umb   <- cargar_umbrales("config/umbrales.yml")

# ---- Datos derivados que no dependen de los filtros -------------------------

meses_comparables <- datos$pagos |>
  filter(periodo != "ENTRENAMIENTO") |>
  distinct(mes_idx, mes_label, periodo) |>
  arrange(mes_idx)

opciones_mes <- list(
  "Validación"  = as.character(meses_comparables$mes_label[meses_comparables$periodo == "VALIDACION"]),
  "Seguimiento" = as.character(meses_comparables$mes_label[meses_comparables$periodo == "SEGUIMIENTO"])
)
ultimo_mes <- tail(as.character(meses_comparables$mes_label), 1)

# Cierres de seguimiento que se pueden elegir (M16 en adelante)
cierres <- as.character(meses_comparables$mes_label[meses_comparables$mes_idx >= umb$politica$primer_mes_seguimiento])
num_mes <- function(etiqueta) as.integer(sub("^M", "", etiqueta))

# Opciones de mes agrupadas por periodo, hasta un mes maximo
opciones_hasta <- function(mes_max, incompletos_desde = NULL) {
  m <- meses_comparables |> filter(mes_idx <= mes_max)
  etiqueta <- as.character(m$mes_label)
  if (!is.null(incompletos_desde)) etiqueta_vis <- ifelse(m$mes_idx > incompletos_desde, paste(etiqueta, "(incompleto)"), etiqueta) else etiqueta_vis <- etiqueta
  nombres <- setNames(etiqueta, etiqueta_vis)
  list("Validación" = nombres[m$periodo == "VALIDACION"], "Seguimiento" = nombres[m$periodo == "SEGUIMIENTO"])
}

variables <- sort(unique(datos$estab$variable))
opciones_variable <- split(variables, familia_variable(variables))

psi_mensual      <- psi_por_mes(datos$estab)
iv_ks            <- iv_ks_por_periodo(datos$estab)
metricas_mensual <- metricas_por_mes(datos$modelo)
roc_base         <- curva_roc(agregado_base_modelo(datos$modelo))

# ---- Interfaz ---------------------------------------------------------------

tema <- bslib::bs_theme(
  version = 5, bg = PAL$fondo, fg = PAL$texto, primary = PAL$acento,
  base_font = bslib::font_google("Space Grotesk", local = FALSE)
)

cierre0 <- tail(cierres, 1)
m0 <- num_mes(cierre0)
rezago <- umb$gini$rezago_meses

selector_mes <- function(id, etiqueta = "Mes a comparar", hasta = m0, incompletos_desde = NULL) {
  opciones <- opciones_hasta(hasta, incompletos_desde)
  selectInput(id, etiqueta, choices = opciones, selected = tail(unlist(opciones, use.names = FALSE), 1), width = "190px")
}

ui <- fluidPage(
  theme = tema,
  tags$head(tags$link(rel = "stylesheet", href = "estilos.css")),

  div(
    class = "cabecera",
    span(class = "etiqueta", "Demo con datos simulados"),
    h1("Seguimiento de recupero de cartera castigada"),
    p("Desempeño de un modelo de probabilidad de pago a 90 días: recupero frente al periodo base,",
      "estabilidad de las variables y poder de discriminación mes a mes.")
  ),

  div(
    class = "barra-cierre",
    selectInput("cierre", "Cierre de seguimiento", choices = cierres, selected = tail(cierres, 1), width = "190px"),
    p(class = "ayuda",
      "Elige hasta qué cierre mirar. El PSI se conoce al cierre; el pago se mide a 90 días, así que los pagos",
      "y el Gini llegan con 3 meses de rezago.")
  ),

  tabsetPanel(
    id = "pestanas", type = "pills",

    # ---- 1. Pagos y recupero ----
    tabPanel(
      "Pagos y recupero",
      div(
        class = "filtros",
        selector_mes("mes_pagos", incompletos_desde = m0 - rezago),
        radioButtons("base_veintil", "Veintil calculado sobre",
                     choices = c("Probabilidad" = "PROB", "Probabilidad × deuda" = "PROB_X_DEUDA"),
                     inline = TRUE),
        checkboxGroupInput("tramos", "Tramo de la cartera",
                           choices = c("Reciente" = "RECIENTE", "Antiguo" = "ANTIGUO"),
                           selected = c("RECIENTE", "ANTIGUO"), inline = TRUE)
      ),
      uiOutput("aviso_incompleto"),
      uiOutput("tarjetas_pagos"),
      div(
        class = "rejilla-2",
        div(class = "panel", plotlyOutput("graf_tasa", height = "340px")),
        div(class = "panel", plotlyOutput("graf_monto", height = "340px"))
      ),
      div(class = "panel", plotlyOutput("graf_evolucion", height = "300px")),
      div(class = "panel", h3("Detalle por veintil"), DTOutput("tabla_veintil"))
    ),

    # ---- 2. Estabilidad ----
    tabPanel(
      "Estabilidad de variables",
      div(
        class = "panel",
        h3("PSI por variable y mes"),
        DTOutput("tabla_psi"),
        p(class = "nota", "Verde bajo 0,10: estable. Ámbar entre 0,10 y 0,25: revisar. Rojo sobre 0,25: cambio relevante.")
      ),
      div(
        class = "filtros",
        selectInput("variable", "Variable", choices = opciones_variable, width = "220px"),
        selector_mes("mes_estab")
      ),
      div(
        class = "rejilla-2",
        div(class = "panel", plotlyOutput("graf_distribucion", height = "340px")),
        div(class = "panel", h3("Detalle por bin"), DTOutput("tabla_distribucion"))
      )
    ),

    # ---- 3. Indicadores del modelo ----
    tabPanel(
      "Indicadores del modelo",
      div(class = "filtros", selector_mes("mes_modelo", hasta = m0 - rezago)),
      uiOutput("tarjetas_modelo"),
      div(
        class = "rejilla-2",
        div(class = "panel", plotlyOutput("graf_roc", height = "360px")),
        div(class = "panel", plotlyOutput("graf_gini", height = "360px"))
      ),
      div(class = "panel", h3("Resumen por periodo"), DTOutput("tabla_periodos"),
          p(class = "nota", "Métricas con todas las cuentas de cada periodo. La fila resaltada es la línea base.")),
      div(class = "panel", h3("Métricas por mes"), DTOutput("tabla_metricas")),
      div(
        class = "rejilla-2",
        div(class = "panel", h3("IV por variable"), DTOutput("tabla_iv"),
            p(class = "nota", "Verde desde 0,10: buen poder predictivo. Ámbar entre 0,02 y 0,10: débil. Rojo bajo 0,02: sin aporte.")),
        div(class = "panel", h3("KS por variable"), DTOutput("tabla_ks"),
            p(class = "nota", "Verde desde 20. Ámbar entre 10 y 20. Rojo bajo 10."))
      )
    ),

    # ---- 4. Alertas y decision ----
    tabPanel(
      "Alertas y decisión",
      uiOutput("tarjetas_alertas"),
      uiOutput("bloque_recomendacion"),
      div(class = "rejilla-2", uiOutput("bloque_checks"),
          div(class = "panel", h3("Reglas de estado y recomendación"), DTOutput("tabla_reglas"),
              p(class = "nota", "Los umbrales están en config/umbrales.yml y se explican en docs/reglas_de_estado.md."))),
      div(class = "rejilla-2",
          div(class = "panel", plotlyOutput("graf_psi_max", height = "300px")),
          div(class = "panel", plotlyOutput("graf_gini_alertas", height = "300px"))),
      uiOutput("bloque_challengers"),
      div(class = "panel", h3("Registro de versiones (model_registry)"), DTOutput("tabla_registro"),
          p(class = "nota", "En producción este registro vive en BigQuery (sql/05_model_registry.sql). Aquí solo existe mientras la sesión está abierta."))
    )
  ),

  div(
    class = "pie",
    "Todos los datos de este panel son simulados. No provienen de ninguna cartera, empresa ni modelo real."
  )
)

# ---- Servidor ---------------------------------------------------------------

ventana_challenger <- function(id, me, umb) {
  v <- umb$challengers[[id]]$ventana
  if (identical(v, "reciente")) sprintf("M%02d a M%02d", me - 13, me - 2) else sprintf("M%02d a M%02d", v[1], v[2])
}

server <- function(input, output, session) {

  cierre_n <- reactive(num_mes(input$cierre))
  mes_ok   <- reactive(mes_completo(cierre_n(), umb))   # ultimo mes con 90 dias completos

  # Al cambiar el cierre, cada selector de mes solo ofrece lo que se conoce en ese cierre
  conservar <- function(actual, limite) {
    if (!is.null(actual) && num_mes(actual) <= limite) actual else sprintf("M%02d", limite)
  }
  observeEvent(input$cierre, {
    m <- cierre_n(); ok <- mes_ok()
    updateSelectInput(session, "mes_pagos", choices = opciones_hasta(m, ok), selected = conservar(input$mes_pagos, m))
    updateSelectInput(session, "mes_estab", choices = opciones_hasta(m),     selected = conservar(input$mes_estab, m))
    updateSelectInput(session, "mes_modelo", choices = opciones_hasta(ok),   selected = conservar(input$mes_modelo, ok))
  })

  # ---- 1. Pagos y recupero ----
  pagos_cierre <- reactive(pagos_al_cierre(datos$pagos, datos$pagos_parcial, cierre_n(), rezago))
  agregado   <- reactive({ req(input$tramos); agregar_pagos(pagos_cierre(), input$base_veintil, input$tramos) })
  base_pagos <- reactive(linea_base_veintil(agregado()))
  totales    <- reactive(totales_mensuales(agregado()))
  datos_mes  <- reactive({ req(num_mes(input$mes_pagos) <= cierre_n()); filter(agregado(), mes_label == input$mes_pagos) })

  output$aviso_incompleto <- renderUI({
    req(num_mes(input$mes_pagos) <= cierre_n())
    k <- cierre_n() - num_mes(input$mes_pagos)
    if (k < rezago) aviso_mes_incompleto(input$mes_pagos, input$cierre, k)
  })
  output$tarjetas_pagos <- renderUI({
    req(num_mes(input$mes_pagos) <= cierre_n())
    tarjetas_pagos(comparar_con_base(totales(), input$mes_pagos), input$mes_pagos)
  })
  output$graf_tasa  <- renderPlotly(grafico_tasa_pago(base_pagos(), datos_mes(), input$mes_pagos))
  output$graf_monto <- renderPlotly(grafico_monto_recuperado(base_pagos(), datos_mes(), input$mes_pagos))
  output$graf_evolucion <- renderPlotly({
    monto_base <- totales() |> filter(periodo == "ENTRENAMIENTO") |> summarise(m = mean(monto_recuperado)) |> pull(m)
    grafico_evolucion(totales() |> filter(mes_idx >= 1), monto_base)
  })
  output$tabla_veintil <- renderDT(tabla_veintil(datos_mes()))

  # ---- 2. Estabilidad (se conoce al cierre) ----
  psi_hasta_cierre <- reactive(filter(psi_mensual, mes_idx <= cierre_n()))
  distribucion <- reactive({
    req(input$variable, num_mes(input$mes_estab) <= cierre_n())
    distribucion_bins(datos$estab, input$variable, input$mes_estab)
  })

  output$tabla_psi          <- renderDT(tabla_psi(psi_hasta_cierre()))
  output$graf_distribucion  <- renderPlotly(grafico_distribucion(distribucion(), input$variable, input$mes_estab))
  output$tabla_distribucion <- renderDT(tabla_distribucion(distribucion()))

  # ---- 3. Indicadores del modelo (solo meses con 90 dias completos) ----
  metricas_completas <- reactive(filter(metricas_mensual, mes_idx <= mes_ok()))

  output$tarjetas_modelo <- renderUI({
    req(num_mes(input$mes_modelo) <= mes_ok())
    tarjetas_modelo(metricas_completas(), input$mes_modelo)
  })

  output$graf_roc <- renderPlotly({
    req(num_mes(input$mes_modelo) <= mes_ok())
    roc_mes <- datos$modelo |> filter(mes_label == input$mes_modelo) |> curva_roc()
    grafico_roc(roc_base, roc_mes, input$mes_modelo)
  })

  gini_ref <- metricas_mensual |> filter(periodo == "ENTRENAMIENTO") |> summarise(g = mean(gini)) |> pull(g)
  output$graf_gini      <- renderPlotly(grafico_gini_mensual(metricas_completas(), gini_ref))
  output$tabla_periodos <- renderDT({
    req(num_mes(input$mes_modelo) <= mes_ok())
    # Solo meses con 90 dias completos: el periodo de seguimiento llega hasta el ultimo mes completo
    tabla_resumen_periodos(resumen_periodos(filter(datos$modelo, mes_idx <= mes_ok()), input$mes_modelo))
  })
  output$tabla_metricas <- renderDT(tabla_metricas(metricas_completas()))
  output$tabla_iv       <- renderDT(tabla_iv(iv_ks))
  output$tabla_ks       <- renderDT(tabla_ks_variable(iv_ks))

  # ---- 4. Alertas y decision ----
  evaluacion <- reactive(evaluar_cierre(datos, psi_mensual, metricas_mensual, cierre_n(), umb))

  output$tarjetas_alertas     <- renderUI(tarjetas_alertas(evaluacion(), umb))
  output$bloque_recomendacion <- renderUI(bloque_recomendacion(evaluacion(), umb))
  output$bloque_checks        <- renderUI(tabla_checks(evaluacion()$calidad))
  output$tabla_reglas         <- renderDT(tabla_reglas(umb))
  output$graf_psi_max         <- renderPlotly(grafico_psi_max(psi_hasta_cierre(), umb))
  output$graf_gini_alertas    <- renderPlotly(grafico_gini_mensual(metricas_completas(), gini_ref))

  # Registro de versiones: se reinicia al cambiar de cierre
  registro_inicial <- function() {
    data.frame(
      Versión = "v1", Ventana = "M01 a M12", Variables = 10L,
      `Gini de evaluación` = fmt_pct(mean(metricas_mensual$gini[metricas_mensual$periodo == "VALIDACION"])),
      Desde = "M13", Estado = "champion", check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  registro <- reactiveVal(registro_inicial())
  observeEvent(input$cierre, registro(registro_inicial()), ignoreInit = TRUE)

  challenger_elegido <- reactive({
    ev <- evaluacion()$challengers
    req(!is.null(ev), input$chal_sel)
    ev[ev$id == input$chal_sel, ]
  })

  output$bloque_challengers <- renderUI({
    r <- evaluacion(); ev <- r$challengers
    if (is.null(ev)) {
      return(div(class = "panel", h3("Challengers"),
                 p(class = "nota", "Los challengers se evalúan cuando el semáforo pasa a aviso o alerta. Con el modelo estable no hay nada que comparar.")))
    }
    if (nrow(registro()) > 1) {
      return(div(class = "panel", h3("Decisión registrada"),
                 p(class = "nota", "Hay un cambio de champion aprobado en esta sesión (ver el registro de versiones)."),
                 actionButton("deshacer", "Deshacer y volver a v1")))
    }
    sugerido <- if (!is.null(r[["recomendado"]])) r[["recomendado"]] else ev$id[which.max(ev$gini)]
    div(class = "panel",
        h3(paste0("Challengers disponibles en ", input$cierre)),
        p(class = "nota", paste0("Regla: entre los challengers con Gini al menos ", format(umb$politica$mejora_minima_gini, decimal.mark = ","),
                                 " sobre el champion y PSI máximo bajo ", formatC(umb$politica$psi_maximo_challenger, format = "f", digits = 2, decimal.mark = ","),
                                 ", se recomienda el de mayor Gini.")),
        DTOutput("tabla_challengers"),
        radioButtons("chal_sel", "Challenger a evaluar", choices = setNames(ev$id, paste("Challenger", ev$id)),
                     selected = sugerido, inline = TRUE),
        uiOutput("accion_aprobar"))
  })

  output$tabla_challengers <- renderDT({
    r <- evaluacion(); ev <- r$challengers; req(!is.null(ev))
    tabla_challengers(ev, attr(ev, "gini_champion"), r$estado$psi_max)
  })

  incumple <- reactive(incumplimientos(evaluacion(), challenger_elegido(), umb))

  output$accion_aprobar <- renderUI({
    inc <- incumple()
    div(class = "accion",
        actionButton("aprobar", paste0("Aprobar cambio a Challenger ", input$chal_sel), class = "btn-aprobar"),
        if (length(inc) > 0) {
          span(class = "msg-excepcion", paste0("Puedes aprobarlo, pero no cumple todas las reglas: ", paste(inc, collapse = "; "), "."))
        } else {
          span(class = "msg-cumple", "Cumple todas las reglas de la política.")
        })
  })

  observeEvent(input$aprobar, {
    inc <- incumple()
    showModal(modalDialog(
      title = paste0("Aprobar Challenger ", input$chal_sel),
      p(paste0("Esto es una demo: no cambia nada real. ¿Registrar a Challenger ", input$chal_sel, " como champion desde ", input$cierre, "?")),
      if (length(inc) > 0) p(class = "msg-excepcion",
                             paste0("Excepción: no cumple todas las reglas. Quedaría registrado como aprobación manual: ",
                                    paste(inc, collapse = "; "), ".")),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("confirmar", if (length(inc) > 0) "Confirmar con excepción" else "Confirmar cambio",
                                    class = "btn-aprobar")),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirmar, {
    removeModal()
    ev <- evaluacion()$challengers; fila <- challenger_elegido(); inc <- incumple()
    reg <- registro(); reg$Estado[reg$Estado == "champion"] <- "retired"
    nuevo <- data.frame(
      Versión = paste0("v2 (Challenger ", fila$id, ")"), Ventana = ventana_challenger(fila$id, mes_ok(), umb),
      Variables = fila$n_variables, `Gini de evaluación` = fmt_pct(fila$gini), Desde = input$cierre,
      Estado = if (length(inc) > 0) "champion (excepción)" else "champion", check.names = FALSE, stringsAsFactors = FALSE
    )
    otros <- data.frame(
      Versión = paste("Challenger", setdiff(ev$id, fila$id)), Ventana = "—", Variables = NA_integer_,
      `Gini de evaluación` = "—", Desde = input$cierre, Estado = "descartado", check.names = FALSE, stringsAsFactors = FALSE
    )
    registro(rbind(reg, nuevo, otros))
  })
  observeEvent(input$deshacer, registro(registro_inicial()))

  output$tabla_registro <- renderDT(tabla_registro(registro()))
}

shinyApp(ui, server)
