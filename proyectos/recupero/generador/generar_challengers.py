"""
generar_challengers.py
Entrena los challengers y la búsqueda aleatoria de hiperparámetros sobre la cartera simulada
y escribe sus resultados como CSV, para que el panel los lea en lugar de tenerlos escritos a mano.

Uso (desde generador/):
    python3 generar_challengers.py              # escribe en ../data y ../app/data

Tablas:
    seguimiento_challengers.csv   Gini mensual de cada challenger, para cada cierre en que se evalúa
                                  columnas: cierre_mes_idx, me_idx, challenger, ventana_ini, ventana_fin,
                                            n_variables, mes_idx, gini
    hiperparametros_trials.csv    búsqueda aleatoria (20 pruebas) sobre el champion, con AUC de validación

Definiciones (las mismas que usa el panel):
    A  mismas 10 variables, ventana reciente  (me-13 a me-2)
    B  sin ext_02 ni ext_03, ventana original (M01 a M12)
    C  sin ext_02, ext_03 ni mor_01, ventana reciente
donde me = último mes con 90 días completos al cierre m (me = m - 3).
"""
import os
import sys

import numpy as np
import pandas as pd
from sklearn.ensemble import RandomForestClassifier
from sklearn.metrics import roc_auc_score

from simulador import VARIABLES, simular
from generar_datos import SEMILLA

EXC = ["ext_02", "ext_03"]
CIERRES = (19, 20, 21)  # cierres en que el semáforo pasa a aviso o alerta


def rf(**kw):
    p = dict(n_estimators=250, max_depth=6, min_samples_leaf=100, class_weight="balanced", n_jobs=-1, random_state=1)
    p.update(kw)
    return RandomForestClassifier(**p)


def gini_mes(modelo, X, df, mes):
    d = df[df.mes_idx == mes]
    return 2 * roc_auc_score(d.pago_a_90_dias, modelo.predict_proba(d[X])[:, 1]) - 1


def main():
    aqui = os.path.dirname(os.path.abspath(__file__))
    destinos = [os.path.join(aqui, "..", "data"), os.path.join(aqui, "..", "app", "data")]
    df = simular(n_por_mes=40000, semilla=SEMILLA)

    filas = []
    for cierre in CIERRES:
        me = cierre - 3
        w = (me - 13, me - 2)
        defs = [("A", VARIABLES, w),
                ("B", [v for v in VARIABLES if v not in EXC], (1, 12)),
                ("C", [v for v in VARIABLES if v not in EXC + ["mor_01"]], w)]
        for nombre, X, (a, b) in defs:
            t = df[(df.mes_idx >= a) & (df.mes_idx <= b)]
            m = rf().fit(t[X], t.pago_a_90_dias)
            for i in range(15, me + 1):
                filas.append(dict(cierre_mes_idx=cierre, me_idx=me, challenger=nombre, ventana_ini=a, ventana_fin=b,
                                  n_variables=len(X), mes_idx=i, gini=round(gini_mes(m, X, df, i), 4)))
        print("cierre", cierre, "listo", flush=True)
    chal = pd.DataFrame(filas)

    # Búsqueda aleatoria sobre el champion: entrena en M01-M12 (muestra), mide AUC en M13-M15
    rng = np.random.default_rng(SEMILLA + 2)
    tr = df[df.periodo == "ENTRENAMIENTO"].sample(150000, random_state=1)
    va = df[df.periodo == "VALIDACION"]
    trials = []
    for k in range(1, 21):
        p = dict(n_estimators=int(rng.choice([100, 150, 200, 250, 300])), max_depth=int(rng.integers(3, 11)),
                 min_samples_leaf=int(rng.choice([20, 50, 100, 200, 400])))
        m = rf(**p).fit(tr[VARIABLES], tr.pago_a_90_dias)
        auc = roc_auc_score(va.pago_a_90_dias, m.predict_proba(va[VARIABLES])[:, 1])
        trials.append(dict(trial_id=k, **p, auc_validacion=round(auc, 4)))
    hp = pd.DataFrame(trials).sort_values("auc_validacion", ascending=False).reset_index(drop=True)
    hp["elegido"] = (hp.index == 0).astype(int)

    for d in destinos:
        chal.to_csv(os.path.join(d, "seguimiento_challengers.csv"), index=False)
        hp.to_csv(os.path.join(d, "hiperparametros_trials.csv"), index=False)
    print(chal.shape, hp.shape); print(hp.head(5).to_string(index=False))


if __name__ == "__main__":
    main()
