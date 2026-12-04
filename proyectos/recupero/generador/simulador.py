"""
simulador.py
Simula una cartera de cuentas castigadas, mes a mes, para el ejemplo de seguimiento
de recupero.

Todo es sintético: las variables, sus relaciones con el pago y el drift se generan
aquí con una semilla fija. No se calibra con ninguna cartera real ni busca parecerse
a una. La misma semilla produce siempre la misma tabla.

Qué entrega (una fila por cuenta y mes):
  - variables del modelo, anonimizadas por familia:
        pag_*  historial de pagos     mor_*  morosidad     ext_*  información externa
  - tramo, meses_desde_castigo y monto_castigado (columnas de estructura)
  - pago_a_90_dias   1 si la cuenta paga dentro de los 90 días siguientes
  - dias_a_pago      día en que paga (1 a 90); vacío si no paga
  - dia_ingreso      día del mes (0 a 29) en que la cuenta entra a la cartera puntuada

Periodos (índice de mes relativo, sin fechas reales):
  M01-M12 ENTRENAMIENTO · M13-M15 VALIDACION · M16-M21 SEGUIMIENTO
  El drift de algunas variables empieza en M16 y crece hasta M21.
"""

import numpy as np
import pandas as pd

VARIABLES = ["pag_01", "pag_02", "pag_03", "mor_01", "mor_02",
             "ext_01", "ext_02", "ext_03", "ext_04", "ext_05"]


def _sigm(x):
    return 1.0 / (1.0 + np.exp(-x))


def periodo_de(mes_idx):
    return np.where(mes_idx <= 12, "ENTRENAMIENTO", np.where(mes_idx <= 15, "VALIDACION", "SEGUIMIENTO"))


def simular(n_por_mes: int = 40000, n_meses: int = 21, semilla: int = 2026,
            fuerza_senal: float = 1.0, sesgo_base: float = -2.6,
            fuerza_drift: float = 1.15, curvatura_drift: float = 1.25, debilitamiento: float = 0.30) -> pd.DataFrame:
    rng = np.random.default_rng(semilla)
    n = n_por_mes * n_meses
    mes = np.repeat(np.arange(1, n_meses + 1), n_por_mes)
    i = np.tile(np.arange(1, n_por_mes + 1), n_meses)
    z = lambda: rng.standard_normal(n)

    # Factores latentes: capacidad de pago de la cuenta y perfil crediticio externo
    capacidad = z()
    perfil_ext = 0.6 * capacidad + 0.8 * z()
    # 0 hasta M15; crece hasta fuerza_drift en M21 (curvatura > 1 la concentra al final)
    drift = (np.maximum(0, mes - 15) / 6.0) ** curvatura_drift * fuerza_drift

    # Variables observables: funciones ruidosas de los factores latentes
    ruido_drift = 0.4
    pag_01 = np.clip(np.round(2.5 + 1.8 * capacidad + 1.2 * z() - 0.5 * drift), 0, 12)
    pag_02 = np.minimum(1.0, np.exp(-3.2 + 0.6 * capacidad + 0.7 * z()))
    mor_01 = np.clip(np.round(120 - 25 * capacidad + 40 * (1.0 + ruido_drift * drift) * z() + 18 * drift), 0, 365)
    mor_02 = _sigm(0.8 - 0.7 * perfil_ext + 0.9 * z())
    ext_01 = _sigm(-0.3 - 0.5 * perfil_ext + 0.9 * z())
    # Con el drift, las variables afectadas además pierden poder de discriminación (más ruido)
    ruido = 1.0 + ruido_drift * drift
    ext_02 = _sigm(-1.5 - 0.3 * perfil_ext + 1.0 * ruido * z() + 0.45 * drift)
    ext_03 = _sigm(-0.5 + 0.5 * perfil_ext + 0.9 * ruido * z() + 0.6 * drift)
    ext_04 = np.exp(0.3 - 0.4 * perfil_ext + 0.5 * z())
    ext_05 = np.maximum(0, np.round(30 - 8 * perfil_ext + 15 * z()))
    monto = np.exp(13.2 + 0.8 * z())
    meses_desde_castigo = np.floor(rng.random(n) * 13).astype(int)
    # pag_03 depende de pag_01
    pag_03 = np.minimum(36, np.maximum(pag_01, np.round(pag_01 * 2 + 2 + 1.5 * z())))

    # Probabilidad real de pago: combina los factores con efectos no lineales (umbrales)
    p_pago = _sigm(
        sesgo_base
        + fuerza_senal * (1.0 - debilitamiento * drift) * (0.7 * capacidad + 0.25 * perfil_ext)
        + fuerza_senal * 0.4 * (pag_01 >= 4)
        - fuerza_senal * 0.5 * (mor_01 > 150)
        - 0.15 * np.log(monto / 540000.0)
    )
    paga = rng.random(n) < p_pago

    # Cuándo paga (si paga): entre 1 y 90 días, con más pagos al comienzo de la ventana
    dias = 1 + np.floor(89 * rng.beta(1.3, 1.9, n)).astype(int)

    df = pd.DataFrame({
        "id_cuenta": mes * 100000 + i,
        "mes_idx": mes,
        "mes_label": ["M%02d" % m for m in mes],
        "periodo": periodo_de(mes),
        "tramo": np.where(meses_desde_castigo < 8, "RECIENTE", "ANTIGUO"),
        "meses_desde_castigo": meses_desde_castigo,
        "monto_castigado": np.round(monto),
        "pag_01": pag_01, "pag_02": pag_02, "pag_03": pag_03,
        "mor_01": mor_01, "mor_02": mor_02,
        "ext_01": ext_01, "ext_02": ext_02, "ext_03": ext_03, "ext_04": ext_04, "ext_05": ext_05,
        "pago_a_90_dias": paga.astype(int),
        "dias_a_pago": np.where(paga, dias, np.nan),
        "dia_ingreso": rng.integers(0, 30, n),
    })
    return df
