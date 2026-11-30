"""Scorecard: de la regresión a puntos por tramo, y de los puntos a SQL.

Funciones puras (sin estado global) para poder probarlas por separado.
Una "regla" describe cómo se agrupa una variable:
  {"tipo": "num", "cortes": [c1, c2, ...]}   tramos (-inf, c1], (c1, c2], ...
  {"tipo": "cat", "categorias": [a, b, ...]}  un tramo por categoría
El tramo -1 es "sin dato".
"""
import numpy as np
import pandas as pd


def asignar_bin(serie, regla):
    """Número de tramo de cada fila; -1 = sin dato."""
    if regla["tipo"] == "cat":
        mapa = {c: i for i, c in enumerate(regla["categorias"])}
        return serie.astype("object").map(mapa).fillna(-1).astype(int).to_numpy()
    out = np.searchsorted(regla["cortes"], serie.to_numpy(float), side="left")
    return np.where(serie.isna().to_numpy(), -1, out)


def construir_tarjeta(tablas, coef, variables, pdo, puntos0, odds0):
    """Puntos por tramo a partir de los coeficientes y el WOE de cada tramo.

    Cada variable aporta 0 puntos en su tramo más riesgoso; el resto de la
    escala queda en `puntos_base`. Devuelve (tarjeta, puntos_base, mapa_puntos).
    """
    B = pdo / np.log(2)
    A = puntos0 - B * np.log(odds0)
    partes = []
    for v in variables:
        t = tablas[v][["bin", "tramo", "n", "tasa_mala", "woe"]].copy()
        t.insert(0, "variable", v)
        t["bruto"] = -B * coef[v] * t["woe"]
        partes.append(t)
    tarjeta = pd.concat(partes, ignore_index=True)
    minimos = tarjeta.groupby("variable")["bruto"].transform("min")
    tarjeta["puntos"] = np.round(tarjeta["bruto"] - minimos).astype(int)
    puntos_base = int(round(A - B * coef["const"] + tarjeta.groupby("variable")["bruto"].min().sum()))
    mapa_puntos = {v: g.set_index("bin")["puntos"] for v, g in tarjeta.groupby("variable")}
    return tarjeta, puntos_base, mapa_puntos


def puntuar(df, variables, reglas, mapa_puntos, puntos_base):
    """Puntaje de cada fila: base + puntos del tramo de cada variable."""
    total = np.full(len(df), float(puntos_base))
    for v in variables:
        b = pd.Series(asignar_bin(df[v], reglas[v]), index=df.index)
        total += b.map(mapa_puntos[v]).fillna(0).to_numpy()
    return total


def sql_variable(variable, regla, mapa):
    """Bloque CASE de una variable. Un tramo sin puntos definidos vale 0."""
    p = lambda i: int(mapa.get(i, 0))
    lineas = []
    if -1 in mapa.index:
        lineas.append(f"      WHEN {variable} IS NULL THEN {p(-1)}")
    if regla["tipo"] == "cat":
        for i, c in enumerate(regla["categorias"]):
            lineas.append(f"      WHEN {variable} = '{str(c).replace(chr(39), chr(39) * 2)}' THEN {p(i)}")
        lineas.append("      ELSE 0")
    else:
        cortes = regla["cortes"]
        for i, c in enumerate(cortes):
            lineas.append(f"      WHEN {variable} <= {c:.10g} THEN {p(i)}")
        lineas.append(f"      ELSE {p(len(cortes))}")
    return "    CASE\n" + "\n".join(lineas) + f"\n    END AS pts_{variable}"


def generar_sql(variables, reglas, mapa_puntos, puntos_base, puntos0, odds0, pdo,
                vista="proyecto-demo.originacion_demo.score_solicitudes",
                tabla="proyecto-demo.originacion_demo.solicitudes"):
    """Consulta que calcula el mismo puntaje que `puntuar`, lista para BigQuery."""
    bloques = ",\n".join(sql_variable(v, reglas[v], mapa_puntos[v]) for v in variables)
    suma = " + ".join(f"pts_{v}" for v in variables)
    return f"""-- ============================================================================
-- 03_scorecard.sql
-- Scorecard de originación como consulta. Generado por el notebook a partir
-- de la tarjeta final (no se edita a mano).
--
-- Datos simulados. Nombres ficticios (proyecto-demo.originacion_demo).
-- Escala: {puntos0} puntos = {odds0}:1 de buenos a malos; {pdo} puntos duplican las odds.
-- ============================================================================

CREATE OR REPLACE VIEW `{vista}` AS
WITH puntos AS (
  SELECT
    id,
{bloques}
  FROM `{tabla}`
)
SELECT
  id,
  {puntos_base} + {suma} AS score
FROM puntos;
"""
