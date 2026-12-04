# Pruebas de las reglas de estado y recomendacion.
# Ejecutar desde la carpeta app/:   Rscript ../pruebas/probar_reglas.R
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(testthat) })
source("R/calculos.R"); source("R/reglas.R")

umb <- cargar_umbrales("config/umbrales.yml")
d <- leer_datos("data")
d$challengers <- readr::read_csv("data/seguimiento_challengers.csv", show_col_types = FALSE)
psi <- psi_por_mes(d$estab)
met <- metricas_por_mes(d$modelo)

test_that("los niveles respetan los umbrales (el limite inferior ya cuenta)", {
  expect_equal(nivel_psi(c(0.0999, 0.10, 0.2499, 0.25), umb), c(0L, 1L, 1L, 2L))
  expect_equal(nivel_gini(c(0.079, 0.08, 0.149, 0.15), umb), c(0L, 1L, 1L, 2L))
  expect_equal(etiqueta_nivel(0:2), c("Estable", "Aviso", "Alerta"))
})

test_that("el Gini solo se conoce con 3 meses de rezago", {
  expect_equal(mes_completo(21, umb), 18)
  expect_equal(mes_completo(16, umb), 13)
})

# Estado y recomendacion esperados en cada cierre del seguimiento
casos <- tibble::tribble(
  ~m, ~nivel, ~seguidas, ~codigo,
  16, 0L, 0L, "ok",
  17, 0L, 0L, "ok",
  18, 0L, 0L, "ok",
  19, 1L, 0L, "aviso",
  20, 2L, 1L, "primera",
  21, 2L, 2L, "sin"
)
for (i in seq_len(nrow(casos))) {
  c <- casos[i, ]
  test_that(paste0("cierre M", c$m, ": estado y recomendacion"), {
    r <- evaluar_cierre(d, psi, met, c$m, umb)
    expect_equal(r$estado$nivel, c$nivel)
    expect_equal(r$alertas_seguidas, c$seguidas)
    expect_equal(r$codigo, c$codigo)
    expect_false(r$puede_cambiar)
  })
}

test_that("antes del seguimiento no se cuentan alertas seguidas", {
  expect_equal(alertas_seguidas(psi, met, 14, umb), 0L)
})

test_that("el PSI de M20 y M21 depende de ext_03", {
  expect_equal(estado_mes(psi, met, 20, umb)$variable, "ext_03")
  expect_gt(estado_mes(psi, met, 21, umb)$psi_max, umb$psi$alerta)
})

test_that("los data quality checks pasan en todos los cierres del seguimiento", {
  for (m in 16:21) expect_true(checks_calidad(d$estab, d$modelo, m, umb)$ok)
})

test_that("si falla un data quality check se pide revisar la fuente antes de decidir", {
  est <- list(nivel = 2L)
  expect_equal(recomendar(est, 5L, FALSE, "A", umb)$codigo, "dq")
})

test_that("la politica pide alertas seguidas y un challenger que cumpla", {
  est <- list(nivel = 2L)
  expect_equal(recomendar(est, 1L, TRUE, "C", umb)$codigo, "primera")
  r <- recomendar(est, 2L, TRUE, "C", umb)
  expect_equal(r$codigo, "cambio"); expect_true(r$puede_cambiar); expect_equal(r[["recomendado"]], "C")
  expect_equal(recomendar(est, 2L, TRUE, NA_character_, umb)$codigo, "sin")
})

test_that("el challenger recomendado es el de mayor Gini entre los que cumplen", {
  ev <- data.frame(id = c("A", "B", "C"), gini = c(0.52, 0.50, 0.51), cumple = c(FALSE, TRUE, TRUE))
  expect_equal(challenger_recomendado(ev), "C")
  ev$cumple <- FALSE
  expect_true(is.na(challenger_recomendado(ev)))
})

test_that("en M21 ningun challenger cumple: B no mejora el Gini y C no lo supera", {
  ev <- evaluar_challengers(d$estab, d$challengers, met, 21, umb)
  expect_false(any(ev$cumple))
  expect_true(all(!ev$ok_gini))
  expect_true(ev$ok_psi[ev$id == "C"])
  expect_false(ev$ok_psi[ev$id == "B"])
})

cat("\nPruebas de reglas: OK\n")
