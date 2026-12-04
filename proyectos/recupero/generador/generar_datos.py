"""
generar_datos.py
Genera las tablas CSV que consume el panel a partir de la cartera simulada.

Pasos:
  1. Simula las cuentas (simulador.py, con semilla fija).
  2. Entrena el modelo en el periodo base (M01-M12), como lo haría BigQuery ML.
  3. Puntúa todos los meses y calcula los veintiles dentro de cada mes.
  4. Agrega los resultados en las tablas del panel.

Uso (desde la carpeta generador/):
    python3 generar_datos.py                  # escribe en ../data y copia a ../app/data
    python3 generar_datos.py --salida otra    # escribe solo en otra carpeta

Tablas que escribe:
    seguimiento_pagos.csv           pagos y recupero por veintil (90 días completos)
    seguimiento_pagos_parcial.csv   lo mismo, observado 0, 1 y 2 meses después del cierre
    seguimiento_estabilidad.csv     distribución de cada variable por decil del periodo base
    seguimiento_modelo.csv          agregado por veintil de probabilidad (ROC, Gini, KS)

Los archivos de cuentas individuales no se guardan: se regeneran con este script.
"""
import argparse
import os
import shutil

import numpy as np
import pandas as pd
from sklearn.ensemble import RandomForestClassifier

from simulador import VARIABLES, simular

SEMILLA = 2026


def ntile(serie, k=20):
    """Equivalente a NTILE(k) de SQL: grupos de igual tamaño; k = mayor valor."""
    r = serie.rank(method="first")
    return np.ceil(r / len(serie) * k).astype(int)


def entrenar_champion(df):
    """Random Forest con el periodo base: referencia local del modelo de BigQuery ML."""
    tr = df.periodo == "ENTRENAMIENTO"
    rf = RandomForestClassifier(n_estimators=250, max_depth=6, min_samples_leaf=100,
                                class_weight="balanced", n_jobs=-1, random_state=1)
    rf.fit(df.loc[tr, VARIABLES], df.loc[tr, "pago_a_90_dias"])
    return rf


def agregar_pagos(df, col_pago, col_monto, extra=None):
    """Pagos y recupero por mes, tramo y veintil, para las dos bases de veintil."""
    claves = ["mes_idx", "mes_label", "periodo"] + (extra or []) + ["tramo"]
    partes = []
    for base, col in [("PROB", "veintil_prob"), ("PROB_X_DEUDA", "veintil_probdeuda")]:
        g = (df.groupby(claves + [col])
               .agg(total=("id_cuenta", "size"), pagadores=(col_pago, "sum"),
                    deuda_total=("monto_castigado", "sum"), monto_recuperado=(col_monto, "sum"))
               .reset_index().rename(columns={col: "veintil"}))
        g.insert(len(claves), "base_veintil", base)
        partes.append(g)
    out = pd.concat(partes, ignore_index=True)
    out["deuda_total"] = out.deuda_total.round().astype(np.int64)
    out["monto_recuperado"] = out.monto_recuperado.round().astype(np.int64)
    out["pagadores"] = out.pagadores.astype(int)
    return out


def tabla_estabilidad(df):
    tr = df.periodo == "ENTRENAMIENTO"
    meses = df[["mes_idx", "mes_label", "periodo"]].drop_duplicates()
    est = []
    for f in VARIABLES:
        bordes = np.unique(np.quantile(df.loc[tr, f], np.linspace(0, 1, 11))[1:-1])
        nb = len(bordes) + 1
        bins = np.searchsorted(bordes, df[f].values, side="right") + 1
        g = (df.assign(bin=bins).groupby(["mes_idx", "bin"])
               .agg(n=("id_cuenta", "size"), tasa_pago=("pago_a_90_dias", "mean")).reset_index())
        full = meses.merge(pd.DataFrame({"bin": range(1, nb + 1)}), how="cross")
        full = full.merge(g, on=["mes_idx", "bin"], how="left")
        full["n"] = full.n.fillna(0).astype(int)
        full.insert(3, "variable", f)
        est.append(full)
    est = pd.concat(est, ignore_index=True)
    est["tasa_pago"] = est.tasa_pago.round(6)
    return est


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--salida", default=None, help="carpeta de salida (por defecto ../data y ../app/data)")
    ap.add_argument("--cuentas-por-mes", type=int, default=40000)
    args = ap.parse_args()

    aqui = os.path.dirname(os.path.abspath(__file__))
    destinos = [args.salida] if args.salida else [os.path.join(aqui, "..", "data"), os.path.join(aqui, "..", "app", "data")]
    os.makedirs(destinos[0], exist_ok=True)

    df = simular(n_por_mes=args.cuentas_por_mes, semilla=SEMILLA)

    # Monto recuperado: si la cuenta paga, recupera una fracción de su deuda
    rng = np.random.default_rng(SEMILLA + 1)
    frac = rng.beta(2, 5, len(df))
    df["monto_recuperado"] = np.where(df.pago_a_90_dias == 1, np.round(df.monto_castigado * frac), 0.0)

    # Modelo (periodo base) y veintiles dentro de cada mes (20 = mayor)
    rf = entrenar_champion(df)
    df["prob_pago_90d"] = rf.predict_proba(df[VARIABLES])[:, 1]
    df["veintil_prob"] = df.groupby("mes_idx").prob_pago_90d.transform(ntile)
    df["veintil_probdeuda"] = df.groupby("mes_idx").apply(
        lambda g: ntile(g.prob_pago_90d * g.monto_castigado), include_groups=False).reset_index(level=0, drop=True)

    # Tabla 1: pagos y recupero con los 90 días completos
    pagos = agregar_pagos(df, "pago_a_90_dias", "monto_recuperado")

    # Tabla 1b: lo observado 0, 1 y 2 meses después del cierre del mes de la cuenta.
    # La cuenta entra el día `dia_ingreso` del mes; al cierre k meses después ya pasaron
    # 30*(k+1) - dia_ingreso días, y solo cuentan los pagos ocurridos hasta entonces.
    partes = []
    for k in (0, 1, 2):
        transcurridos = 30 * (k + 1) - df.dia_ingreso
        visto = (df.pago_a_90_dias == 1) & (df.dias_a_pago <= transcurridos)
        d = df.assign(pago_visto=visto.astype(int), monto_visto=np.where(visto, df.monto_recuperado, 0.0))
        t = agregar_pagos(d, "pago_visto", "monto_visto")
        t.insert(3, "meses_desde_cierre", k)
        partes.append(t)
    parcial = pd.concat(partes, ignore_index=True)

    # Tabla 2: estabilidad de variables (deciles del periodo base)
    est = tabla_estabilidad(df)

    # Tabla 3: agregado por veintil de probabilidad (para ROC / Gini / KS)
    modelo = (df.groupby(["mes_idx", "mes_label", "periodo", "veintil_prob"])
                .agg(total=("id_cuenta", "size"), pagadores=("pago_a_90_dias", "sum")).reset_index())

    tablas = {"seguimiento_pagos.csv": pagos, "seguimiento_pagos_parcial.csv": parcial,
              "seguimiento_estabilidad.csv": est, "seguimiento_modelo.csv": modelo}
    for carpeta in destinos:
        os.makedirs(carpeta, exist_ok=True)
        for nombre, t in tablas.items():
            t.to_csv(os.path.join(carpeta, nombre), index=False)
    print({n: t.shape for n, t in tablas.items()})
    print("escrito en:", [os.path.normpath(c) for c in destinos])


if __name__ == "__main__":
    main()
