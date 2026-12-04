-- ============================================================================
-- 05_model_registry.sql
-- Registro de versiones del modelo: que version esta en uso, con que datos se
-- entreno y quien aprobo el cambio.
--
-- Script de referencia con nombres ficticios (proyecto-demo.recupero_demo).
-- La recomendacion de reentrenar la entrega la regla (docs/reglas_de_estado.md);
-- el cambio de champion lo aprueba una persona y queda registrado aqui.
-- ============================================================================

-- 1. Tabla (se crea una sola vez)
CREATE TABLE IF NOT EXISTS `proyecto-demo.recupero_demo.model_registry` (
  version          STRING    OPTIONS (description = 'Version del modelo (v1, v2, ...)'),
  modelo_bq        STRING    OPTIONS (description = 'Nombre del modelo en BigQuery ML'),
  ventana_ini      INT64     OPTIONS (description = 'Primer mes de entrenamiento'),
  ventana_fin      INT64     OPTIONS (description = 'Ultimo mes de entrenamiento'),
  n_variables      INT64     OPTIONS (description = 'Variables usadas'),
  gini_evaluacion  FLOAT64   OPTIONS (description = 'Gini en los meses de evaluacion'),
  estado           STRING    OPTIONS (description = 'champion, challenger, retired o descartado'),
  desde_mes        INT64     OPTIONS (description = 'Cierre desde el que rige'),
  aprobado_por     STRING    OPTIONS (description = 'Quien aprobo el cambio'),
  excepcion        STRING    OPTIONS (description = 'Reglas que no cumplia al aprobarse (vacio si cumplia todas)'),
  registrado_en    TIMESTAMP OPTIONS (description = 'Momento del registro')
)
OPTIONS (description = 'Registro de versiones del modelo de recupero (datos simulados)');


-- 2. Version inicial (solo si el registro esta vacio)
INSERT INTO `proyecto-demo.recupero_demo.model_registry`
SELECT 'v1', 'modelo_recupero_rf_v1', 1, 12, 10, 0.508, 'champion', 13, 'equipo de modelos', '', CURRENT_TIMESTAMP()
FROM (SELECT 1)
WHERE NOT EXISTS (SELECT 1 FROM `proyecto-demo.recupero_demo.model_registry`);


-- 3. Aprobar un cambio de champion
--    Retira al champion actual y registra la nueva version, todo dentro de una transaccion.
--    `excepcion` queda vacio si el challenger cumplia la regla; si no, se escribe que incumplia.
DECLARE nueva_version STRING DEFAULT 'v2';
DECLARE nuevo_modelo  STRING DEFAULT 'modelo_recupero_rf_v2';
DECLARE desde         INT64  DEFAULT 21;
DECLARE aprueba       STRING DEFAULT 'nombre.apellido';
DECLARE excepcion_txt STRING DEFAULT '';

ASSERT NOT EXISTS (
  SELECT 1 FROM `proyecto-demo.recupero_demo.model_registry` WHERE version = nueva_version
) AS 'La version ya existe en el registro';

BEGIN
  BEGIN TRANSACTION;

  UPDATE `proyecto-demo.recupero_demo.model_registry`
  SET estado = 'retired'
  WHERE estado = 'champion';

  INSERT INTO `proyecto-demo.recupero_demo.model_registry`
  VALUES (nueva_version, nuevo_modelo, 5, 16, 10, NULL, 'champion', desde, aprueba, excepcion_txt, CURRENT_TIMESTAMP());

  COMMIT TRANSACTION;
EXCEPTION WHEN ERROR THEN
  ROLLBACK TRANSACTION;
  RAISE USING MESSAGE = @@error.message;
END;


-- 4. Garantia: nunca debe haber mas de un champion
ASSERT (
  SELECT COUNT(*) FROM `proyecto-demo.recupero_demo.model_registry` WHERE estado = 'champion'
) = 1 AS 'Debe existir exactamente un champion';
