# Reglas de estado y recomendación de reentrenamiento

Este documento explica cómo el panel decide si el modelo de recupero está estable y cuándo recomienda reentrenar o cambiar a un challenger. Los datos son simulados.

**Los umbrales viven en un solo archivo: [`app/config/umbrales.yml`](../app/config/umbrales.yml).** El código ([`app/R/reglas.R`](../app/R/reglas.R)), las pruebas y este documento se leen contra él. Los valores que aparecen abajo son los del archivo en esta versión.

## 1. Qué se mide y cuándo se conoce

| Indicador | Qué compara | Cuándo se conoce |
|---|---|---|
| PSI máximo | Cada variable del mes contra su distribución en el periodo de entrenamiento; se toma la variable con mayor PSI | Al cierre del mes, apenas se puntúa |
| Caída del Gini | Gini promedio de 3 meses frente al Gini base (promedio del entrenamiento) | Con 3 meses de rezago: el pago se mide a 90 días, así que al cierre `m` el último mes completo es `m − 3` |

Por eso la tabla de estado mezcla dos relojes: el PSI mira el mes que cierra y el Gini mira un mes pasado.

## 2. Estado del mes

Cada indicador tiene tres niveles y el estado del mes es el peor de los dos.

| Nivel | PSI máximo | Caída del Gini |
|---|---|---|
| Estable | menor a 0,10 | menor a 8 % |
| Aviso | desde 0,10 | desde 8 % |
| Alerta | desde 0,25 | desde 15 % |

El umbral inferior ya cuenta: un PSI de exactamente 0,10 es Aviso.

## 3. Recomendación

La recomendación se decide en este orden; gana la primera condición que se cumple.

| Orden | Situación | Recomendación |
|---|---|---|
| 1 | Falla algún data quality check | Revisar la fuente antes de decidir |
| 2 | Estado Estable | No reentrenar |
| 3 | Estado Aviso | No reentrenar todavía; preparar challengers |
| 4 | Alerta, pero menos de 2 meses seguidos | Confirmar en el próximo cierre |
| 5 | Alerta 2 meses seguidos y hay un challenger que cumple | Reentrenar: se recomienda el challenger de mayor Gini |
| 6 | Alerta 2 meses seguidos y ninguno cumple | Reentrenar: ningún challenger cumple la regla; probar otra ventana u otras variables |

Las alertas seguidas se cuentan desde el primer mes de seguimiento (M16).

### Cuándo un challenger cumple

Debe cumplir las dos condiciones a la vez:

- **Gini:** su Gini promedio en `me − 1` y `me` supera al del champion en al menos 0,005.
- **Estabilidad:** su PSI máximo, medido contra su propia ventana de entrenamiento, es menor a 0,10.

Los challengers se entrenan con 12 meses que terminan en `me − 2` y se comparan en los dos últimos meses con 90 días completos.

## 4. Data quality checks

| Check | Pasa si |
|---|---|
| Esquema y columnas | Están todas las variables del modelo |
| Volumen del mes | El número de cuentas es igual en todas las variables y está a ±10 % del primer mes |
| Bins sin historia | Menos de 1 % de las cuentas cae en bins que no existían en el entrenamiento |
| Consistencia entre tablas | El total de la tabla del modelo coincide con el de las variables |

## 5. Aprobación manual

La regla recomienda, pero la decisión es de una persona. En el panel se puede aprobar un challenger aunque no cumpla las reglas. En ese caso el panel muestra en rojo cuáles incumple y el registro de versiones deja el champion marcado como aprobación con excepción.

## 6. Qué se probó

`pruebas/probar_reglas.R` verifica los umbrales en sus límites, el rezago del Gini, el estado y la recomendación de cada cierre del seguimiento (M16 a M21), la lógica de decisión y la elegibilidad de los challengers.

`pruebas/backtest_reglas.R` aplica la regla a M13–M21 y escribe `data/backtest_reglas.csv`. Resultado con los datos simulados:

| Mes | PSI máximo | Estado | Recomendación |
|---|---|---|---|
| M13 a M18 | 0,000 a 0,092 | Estable | No reentrenar |
| M19 | 0,167 | Aviso | No reentrenar todavía |
| M20 | 0,276 | Alerta | Confirmar en el próximo cierre |
| M21 | 0,390 | Alerta (2.º mes seguido) | Reentrenar: ningún challenger cumple la regla |

No hay alertas en los meses de validación (M13 a M15), que no tienen drift. En M21 ninguno de los tres challengers cumple: A y B no mejoran el Gini y tienen PSI sobre 0,10; C queda estable en PSI (0,068) pero su Gini es menor al del champion.

## 7. Límites

- Es un ejemplo con datos sintéticos: los umbrales son razonables pero no están calibrados contra ninguna cartera.
- El backtest usa el mismo escenario con el que se diseñaron los umbrales; no prueba que la regla generalice a otro drift.
- Con 6 meses de seguimiento no se puede estimar la tasa de falsas alarmas.
