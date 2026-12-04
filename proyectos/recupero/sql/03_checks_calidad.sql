-- ============================================================================
-- 03_checks_calidad.sql
-- Data quality checks del mes, ANTES de puntuar. Deja el resultado en una tabla
-- y detiene el proceso si algun check falla.
--
-- Script de referencia con nombres ficticios (proyecto-demo.recupero_demo).
-- Son los mismos cuatro checks que evalua el panel (app/R/reglas.R); los
-- umbrales estan en app/config/umbrales.yml (calidad_datos).
-- ============================================================================

DECLARE mes_scoring INT64 DEFAULT 16;
DECLARE tolerancia_volumen FLOAT64 DEFAULT 0.10;   -- calidad_datos.volumen_tolerancia
DECLARE max_bins_sin_historia FLOAT64 DEFAULT 0.01; -- calidad_datos.bins_sin_historia_max


-- 1. Tabla de resultados (se crea una sola vez)
CREATE TABLE IF NOT EXISTS `proyecto-demo.recupero_demo.checks_calidad` (
  mes_idx      INT64     OPTIONS (description = 'Mes revisado (indice relativo)'),
  check_nombre STRING    OPTIONS (description = 'Nombre del check'),
  ok           BOOL      OPTIONS (description = 'TRUE si el check pasa'),
  detalle      STRING    OPTIONS (description = 'Valor observado'),
  computed_at  TIMESTAMP OPTIONS (description = 'Momento de la revision')
)
PARTITION BY RANGE_BUCKET(mes_idx, GENERATE_ARRAY(1, 121, 1))
OPTIONS (description = 'Resultado de los data quality checks por mes (datos simulados)');


-- 2. Checks
CREATE TEMP TABLE resultado AS
WITH mes AS (
  SELECT * FROM `proyecto-demo.recupero_demo.tablon_modelo` WHERE mes_idx = mes_scoring
),
base AS (
  SELECT COUNT(*) AS cuentas_base
  FROM `proyecto-demo.recupero_demo.tablon_modelo` WHERE mes_idx = 1
),
esquema AS (
  -- Ninguna variable del modelo llega completamente nula
  SELECT
    COUNTIF(pag_01 IS NOT NULL) > 0 AND COUNTIF(pag_02 IS NOT NULL) > 0 AND COUNTIF(pag_03 IS NOT NULL) > 0
    AND COUNTIF(mor_01 IS NOT NULL) > 0 AND COUNTIF(mor_02 IS NOT NULL) > 0
    AND COUNTIF(ext_01 IS NOT NULL) > 0 AND COUNTIF(ext_02 IS NOT NULL) > 0 AND COUNTIF(ext_03 IS NOT NULL) > 0
    AND COUNTIF(ext_04 IS NOT NULL) > 0 AND COUNTIF(ext_05 IS NOT NULL) > 0 AS ok
  FROM mes
),
nuevos AS (
  -- Proporcion de cuentas del mes que caen en bins sin ninguna cuenta en el periodo base,
  -- sobre las 10 variables (distribucion_variables es la tabla que lee el panel)
  SELECT SAFE_DIVIDE(SUM(IF(IFNULL(b.n_base, 0) = 0, a.n, 0)), SUM(a.n)) AS prop
  FROM (
    SELECT variable, bin, n FROM `proyecto-demo.recupero_demo.distribucion_variables`
    WHERE mes_idx = mes_scoring
  ) a
  LEFT JOIN (
    SELECT variable, bin, SUM(n) AS n_base FROM `proyecto-demo.recupero_demo.distribucion_variables`
    WHERE mes_idx BETWEEN 1 AND 12 GROUP BY variable, bin
  ) b USING (variable, bin)
)
SELECT mes_scoring AS mes_idx, 'Esquema y columnas' AS check_nombre,
       (SELECT ok FROM esquema) AS ok, '10 variables con datos' AS detalle, CURRENT_TIMESTAMP() AS computed_at
UNION ALL
SELECT mes_scoring, 'Volumen del mes',
       ABS(SAFE_DIVIDE((SELECT COUNT(*) FROM mes), (SELECT cuentas_base FROM base)) - 1) <= tolerancia_volumen,
       FORMAT('%d cuentas (base %d)', (SELECT COUNT(*) FROM mes), (SELECT cuentas_base FROM base)),
       CURRENT_TIMESTAMP()
UNION ALL
SELECT mes_scoring, 'Bins sin historia',
       (SELECT prop FROM nuevos) < max_bins_sin_historia,
       FORMAT('%.2f %% de las cuentas', 100 * (SELECT prop FROM nuevos)),
       CURRENT_TIMESTAMP()
UNION ALL
SELECT mes_scoring, 'Consistencia entre tablas',
       -- Si el mes ya fue puntuado, el scoring debe tener las mismas cuentas que la entrada
       (SELECT COUNT(*) FROM `proyecto-demo.recupero_demo.scoring_mensual` WHERE mes_idx = mes_scoring) IN
         (0, (SELECT COUNT(*) FROM mes)),
       'scoring_mensual frente a tablon_modelo',
       CURRENT_TIMESTAMP();


-- 3. Guardar (idempotente) y detener si algo falla
DELETE FROM `proyecto-demo.recupero_demo.checks_calidad` WHERE mes_idx = mes_scoring;
INSERT INTO `proyecto-demo.recupero_demo.checks_calidad` SELECT * FROM resultado;

ASSERT NOT EXISTS (SELECT 1 FROM resultado WHERE NOT ok)
  AS 'Falla al menos un data quality check: revisar la fuente antes de puntuar (ver checks_calidad)';
