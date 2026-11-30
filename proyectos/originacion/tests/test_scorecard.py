"""Pruebas del scorecard: `pytest tests/` desde proyectos/originacion/."""
import re
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from scorecard import asignar_bin, construir_tarjeta, generar_sql, puntuar

REGLAS = {
    "edad": {"tipo": "num", "cortes": [30.0, 45.5]},
    "uso": {"tipo": "num", "cortes": [0.5]},
    "zona": {"tipo": "cat", "categorias": ["norte", "O'higgins", "sur"]},
}
VARS = list(REGLAS)


def _tablas():
    def t(woes, n=100):
        k = len(woes)
        return pd.DataFrame({"bin": list(range(k)), "tramo": [str(i) for i in range(k)],
                             "n": [n] * k, "tasa_mala": [0.05] * k, "woe": woes})
    # edad y uso con tramo "sin dato" (-1); zona sin él
    ed = t([0.6, 0.0, -0.5]); ed.loc[len(ed)] = [-1, "sin dato", 10, 0.05, 0.1]
    us = t([-0.4, 0.7]);      us.loc[len(us)] = [-1, "sin dato", 10, 0.05, 0.0]
    return {"edad": ed, "uso": us, "zona": t([0.2, -0.3, 0.4])}


COEF = pd.Series({"const": -2.5, "edad": 1.0, "uso": 0.8, "zona": 1.2})


@pytest.fixture
def tarjeta():
    return construir_tarjeta(_tablas(), COEF, VARS, pdo=30, puntos0=600, odds0=20)


@pytest.fixture
def datos():
    rng = np.random.default_rng(1)
    n = 500
    df = pd.DataFrame({
        "id": np.arange(n),
        "edad": rng.uniform(18, 70, n),
        "uso": rng.uniform(0, 1.2, n),
        "zona": rng.choice(["norte", "O'higgins", "sur"], n),
    })
    df.loc[::17, "edad"] = np.nan       # incluye faltantes
    df.loc[::23, "uso"] = np.nan
    return df


def test_cada_variable_tiene_minimo_cero_puntos(tarjeta):
    t, _, _ = tarjeta
    assert (t.groupby("variable")["puntos"].min() == 0).all()


def test_mas_woe_menos_puntos(tarjeta):
    """WOE alto = más riesgo, por lo tanto menos puntos dentro de una variable."""
    t, _, _ = tarjeta
    for _, g in t.groupby("variable"):
        g = g.sort_values("woe")
        assert (g["puntos"].diff().dropna() <= 0).all()


def test_asignar_bin_numerica_y_faltantes():
    s = pd.Series([10.0, 30.0, 30.1, 46.0, np.nan])
    assert list(asignar_bin(s, REGLAS["edad"])) == [0, 0, 1, 2, -1]


def test_asignar_bin_categorica_y_desconocida():
    s = pd.Series(["norte", "sur", "otra", None])
    assert list(asignar_bin(s, REGLAS["zona"])) == [0, 2, -1, -1]


def test_sql_da_el_mismo_puntaje_que_python(tarjeta, datos):
    """Prueba clave: lo que se evalúa en Python es lo que correría en SQL."""
    _, base, mapa = tarjeta
    sql = generar_sql(VARS, REGLAS, mapa, base, 600, 20, 30)
    consulta = re.sub(r"(?s)^.*?CREATE OR REPLACE VIEW `[^`]+` AS\n", "", sql)
    consulta = consulta.replace("`proyecto-demo.originacion_demo.solicitudes`", "solicitudes").rstrip().rstrip(";")
    con = sqlite3.connect(":memory:")
    datos.to_sql("solicitudes", con, index=False)
    en_sql = pd.read_sql_query(consulta, con).set_index("id")["score"].sort_index()
    con.close()
    en_py = pd.Series(puntuar(datos, VARS, REGLAS, mapa, base), index=datos["id"]).sort_index()
    assert (en_sql.to_numpy() == en_py.to_numpy()).all()


def test_sql_se_genera_sin_editar_a_mano(tarjeta):
    _, base, mapa = tarjeta
    sql = generar_sql(VARS, REGLAS, mapa, base, 600, 20, 30)
    assert "no se edita a mano" in sql and f"{base} +" in sql
