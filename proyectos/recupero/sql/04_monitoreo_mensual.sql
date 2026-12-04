-- ============================================================================
-- 04_monitoreo_mensual.sql
-- Monitoreo del modelo: PSI por variable (inmediato) y Gini (con rezago).
--
-- Script de referencia con nombres ficticios (proyecto-demo.recupero_demo).
-- Cada fila guarda la version del modelo y el momento del calculo, para poder
-- reconstruir despues que modelo se estaba midiendo.
-- ============================================================================

-- Los nombres de las variables no coinciden con los de las columnas (evita comparaciones del tipo col = col)
DECLARE cierre INT64 DEFAULT 21;                           -- cierre que se monitorea
DECLARE mes_ok INT64 DEFAULT cierre - 3;                   -- ultimo mes con 90 dias completos (gini.rezago_meses)
DECLARE piso FLOAT64 DEFAULT 0.0001;                       -- psi.piso
DECLARE version_modelo STRING DEFAULT (
  SELECT version FROM `proyecto-demo.recupero_demo.model_registry` WHERE estado = 'champion'
);


-- 1. Tabla de monitoreo (se crea una sola vez): un registro por cierre, metrica y variable
CREATE TABLE IF NOT EXISTS `proyecto-demo.recupero_demo.monitoreo_modelo` (
  mes_cierre    INT64     OPTIONS (description = 'Cierre en que se calculo la metrica'),
  mes_medido    INT64     OPTIONS (description = 'Mes al que corresponde la metrica (difiere del cierre en el Gini)'),
  metrica       STRING    OPTIONS (description = 'PSI o GINI'),
  variable      STRING    OPTIONS (description = 'Variable (solo para PSI)'),
  valor         FLOAT64   OPTIONS (description = 'Valor de la metrica'),
  model_version STRING    OPTIONS (description = 'Version del modelo vigente al calcular'),
  computed_at   TIMESTAMP OPTIONS (description = 'Momento del calculo')
)
PARTITION BY RANGE_BUCKET(mes_cierre, GENERATE_ARRAY(1, 121, 1))
CLUSTER BY metrica, variable
OPTIONS (description = 'Metricas mensuales de monitoreo (datos simulados)');


-- 2. Distribucion por decil del periodo base y del mes (una tabla agregada por variable)
--    `distribucion_variables` ya trae, por mes, variable y decil base, el numero de cuentas
--    (es la misma tabla que lee el panel como seguimiento_estabilidad).
CREATE TEMP TABLE psi_mes AS
WITH base AS (
  SELECT variable, bin, SUM(n) / SUM(SUM(n)) OVER (PARTITION BY variable) AS p_base
  FROM `proyecto-demo.recupero_demo.distribucion_variables`
  WHERE mes_idx BETWEEN 1 AND 12
  GROUP BY variable, bin
),
actual AS (
  SELECT variable, bin, n / SUM(n) OVER (PARTITION BY variable) AS p_mes
  FROM `proyecto-demo.recupero_demo.distribucion_variables`
  WHERE mes_idx = cierre
)
SELECT
  a.variable,
  SUM((GREATEST(a.p_mes, piso) - GREATEST(IFNULL(b.p_base, 0), piso))
      * LN(GREATEST(a.p_mes, piso) / GREATEST(IFNULL(b.p_base, 0), piso))) AS psi
FROM actual a
LEFT JOIN base b USING (variable, bin)
GROUP BY a.variable;


-- 3. Gini del ultimo mes completo, desde el scoring y el pago observado
--    Gini = 2 * AUC - 1; el AUC se calcula con la formula de rangos (Mann-Whitney).
CREATE TEMP TABLE gini_mes AS
WITH puntuado AS (
  SELECT s.prob_pago_90d AS prob, t.pago_a_90_dias AS y
  FROM `proyecto-demo.recupero_demo.scoring_mensual` s
  JOIN `proyecto-demo.recupero_demo.tablon_modelo` t USING (id_cuenta, mes_idx)
  WHERE s.mes_idx = mes_ok
),
rangos AS (
  SELECT y, RANK() OVER (ORDER BY prob) AS r FROM puntuado
),
conteos AS (
  SELECT COUNTIF(y = 1) AS n1, COUNTIF(y = 0) AS n0, SUM(IF(y = 1, r, 0)) AS suma_r1 FROM rangos
)
SELECT 2 * ((suma_r1 - n1 * (n1 + 1) / 2) / (n1 * n0)) - 1 AS gini FROM conteos;


-- 4. Guardar el cierre (idempotente)
BEGIN
  BEGIN TRANSACTION;

  DELETE FROM `proyecto-demo.recupero_demo.monitoreo_modelo` WHERE mes_cierre = cierre;

  INSERT INTO `proyecto-demo.recupero_demo.monitoreo_modelo`
  SELECT cierre, cierre, 'PSI', variable, psi, version_modelo, CURRENT_TIMESTAMP() FROM psi_mes
  UNION ALL
  SELECT cierre, mes_ok, 'GINI', NULL, gini, version_modelo, CURRENT_TIMESTAMP() FROM gini_mes;

  COMMIT TRANSACTION;
EXCEPTION WHEN ERROR THEN
  ROLLBACK TRANSACTION;
  RAISE USING MESSAGE = @@error.message;
END;


-- 5. Lo que lee el panel / la alerta: peor PSI y su variable
SELECT mes_cierre, variable, ROUND(valor, 4) AS psi_max, model_version
FROM `proyecto-demo.recupero_demo.monitoreo_modelo`
WHERE mes_cierre = cierre AND metrica = 'PSI'
ORDER BY valor DESC
LIMIT 1;
