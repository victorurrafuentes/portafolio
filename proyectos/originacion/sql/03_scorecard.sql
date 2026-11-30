-- ============================================================================
-- 03_scorecard.sql
-- Scorecard de originación como consulta. Generado por el notebook a partir
-- de la tarjeta final (no se edita a mano).
--
-- Datos simulados. Nombres ficticios (proyecto-demo.originacion_demo).
-- Escala: 600 puntos = 20:1 de buenos a malos; 30 puntos duplican las odds.
-- ============================================================================

CREATE OR REPLACE VIEW `proyecto-demo.originacion_demo.score_solicitudes` AS
WITH puntos AS (
  SELECT
    id,
    CASE
      WHEN bur_deuda_ingreso IS NULL THEN 19
      WHEN bur_deuda_ingreso <= 0.1494663234 THEN 41
      WHEN bur_deuda_ingreso <= 0.3591877174 THEN 33
      WHEN bur_deuda_ingreso <= 0.528952738 THEN 25
      WHEN bur_deuda_ingreso <= 0.693802198 THEN 20
      WHEN bur_deuda_ingreso <= 0.89386407 THEN 16
      ELSE 0
    END AS pts_bur_deuda_ingreso,
    CASE
      WHEN bur_uso_linea IS NULL THEN 40
      WHEN bur_uso_linea <= 0.5 THEN 54
      WHEN bur_uso_linea <= 0.75 THEN 39
      WHEN bur_uso_linea <= 1 THEN 16
      ELSE 0
    END AS pts_bur_uso_linea,
    CASE
      WHEN int_meses_compra_12m <= 3 THEN 0
      WHEN int_meses_compra_12m <= 4 THEN 7
      WHEN int_meses_compra_12m <= 5 THEN 11
      WHEN int_meses_compra_12m <= 6 THEN 14
      WHEN int_meses_compra_12m <= 7 THEN 17
      ELSE 24
    END AS pts_int_meses_compra_12m,
    CASE
      WHEN bur_mora_max_6m IS NULL THEN 46
      WHEN bur_mora_max_6m <= 0 THEN 61
      WHEN bur_mora_max_6m <= 1 THEN 39
      ELSE 0
    END AS pts_bur_mora_max_6m,
    CASE
      WHEN pat_valor_inmuebles <= 0 THEN 0
      WHEN pat_valor_inmuebles <= 9298351.166 THEN 9
      WHEN pat_valor_inmuebles <= 22335914.85 THEN 13
      ELSE 21
    END AS pts_pat_valor_inmuebles,
    CASE
      WHEN dem_edad <= 30 THEN 0
      WHEN dem_edad <= 40 THEN 13
      WHEN dem_edad <= 55 THEN 24
      ELSE 35
    END AS pts_dem_edad,
    CASE
      WHEN pat_n_vehiculos <= 0 THEN 0
      WHEN pat_n_vehiculos <= 1 THEN 4
      ELSE 8
    END AS pts_pat_n_vehiculos,
    CASE
      WHEN bur_consultas_3m IS NULL THEN 10
      WHEN bur_consultas_3m <= 0 THEN 19
      WHEN bur_consultas_3m <= 1 THEN 15
      WHEN bur_consultas_3m <= 2 THEN 9
      ELSE 0
    END AS pts_bur_consultas_3m,
    CASE
      WHEN dem_antig_laboral_meses <= 20 THEN 0
      WHEN dem_antig_laboral_meses <= 34 THEN 3
      WHEN dem_antig_laboral_meses <= 47 THEN 6
      WHEN dem_antig_laboral_meses <= 65 THEN 8
      WHEN dem_antig_laboral_meses <= 92 THEN 8
      ELSE 11
    END AS pts_dem_antig_laboral_meses,
    CASE
      WHEN int_recencia_compra IS NULL THEN 0
      WHEN int_recencia_compra <= 0 THEN 25
      WHEN int_recencia_compra <= 1 THEN 22
      WHEN int_recencia_compra <= 2 THEN 21
      WHEN int_recencia_compra <= 3 THEN 20
      WHEN int_recencia_compra <= 5 THEN 20
      ELSE 17
    END AS pts_int_recencia_compra
  FROM `proyecto-demo.originacion_demo.solicitudes`
)
SELECT
  id,
  337 + pts_bur_deuda_ingreso + pts_bur_uso_linea + pts_int_meses_compra_12m + pts_bur_mora_max_6m + pts_pat_valor_inmuebles + pts_dem_edad + pts_pat_n_vehiculos + pts_bur_consultas_3m + pts_dem_antig_laboral_meses + pts_int_recencia_compra AS score
FROM puntos;
