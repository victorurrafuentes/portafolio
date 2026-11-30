# Modelo de originación (ejemplo con datos simulados)

Ejemplo de la metodología de construcción de un score de originación, de principio a fin. **Todos los datos son simulados** por `simulador.py`; no provienen de ninguna cartera, empresa o modelo real, y los costos y factores usados en la estrategia son supuestos inventados.

Página publicada: https://victorurrafuentes.github.io/portafolio/proyectos/originacion/notebook/originacion.html

## Flujo

1. Muestreo y partición (entrenamiento, prueba y fuera de tiempo)
2. Binning, WOE e IV
3. Selección de variables (IV, VIF, política) y modelo de referencia XGBoost con búsqueda aleatoria
4. Inferencia de rechazados (aumento difuso), validada contra la verdad simulada
5. Revisión de estabilidad y sentido de negocio de las variables
6. Modelos candidatos (regresión logística ponderada) y elección del más simple
7. Scorecard en puntos, bandas de score, bad rate y PSI
8. Estrategia de aprobación frente a la política vigente (escenarios, barrido de tasas y sensibilidad al factor de castigo)
9. Del notebook a producción: scorecard generado como SQL y verificado

## Contenido

- `simulador.py`: genera la población simulada (108.000 solicitudes, 24 meses).
- `scorecard.py`: puntos por tramo, puntaje y generación del SQL.
- `notebook/originacion.ipynb`: el análisis completo, ya ejecutado.
- `sql/03_scorecard.sql`: scorecard generado por el notebook.

## Cómo ejecutarlo

```
pip install -r requirements.txt
jupyter lab notebook/originacion.ipynb
```

El notebook importa `simulador.py` y genera los datos con semilla fija, así que no hay archivos de datos que descargar. Ejecutarlo completo toma menos de un minuto.

## Pruebas

Las pruebas verifican que el SQL dé el mismo puntaje que Python, incluyendo faltantes y categorías:

```
pip install pytest
pytest tests/
```
