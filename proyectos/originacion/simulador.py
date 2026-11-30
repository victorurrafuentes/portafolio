"""
simulador.py
Simulador de solicitudes de crédito para el ejemplo de modelo de originación.

Todo es sintético: las variables, sus relaciones con el riesgo, la política de
aprobación y los resultados se generan aquí con una semilla fija. No se calibra
con ninguna cartera real ni busca parecerse a una.

Qué entrega (una fila por solicitud):
  - variables del solicitante, agrupadas por familia (prefijo):
        dem_  demográficas        bur_  información externa (buró)
        int_  comportamiento      pat_  patrimonio
        ctx_  contexto de la solicitud
  - aprobado       decisión de una política vigente simulada (1 = aprobada)
  - bad            resultado observado: 1 = mal pagador, 0 = buen pagador;
                   solo existe para las aprobadas (vacío en las rechazadas)
  - bad_verdad     resultado "verdadero" de TODAS las solicitudes. En la vida real
                   no existe; aquí sirve solo para comprobar qué tan bien la
                   inferencia de rechazados recupera lo que no se observa.
"""

import numpy as np
import pandas as pd


def _logistica(x):
    return 1.0 / (1.0 + np.exp(-x))


def simular(n_por_mes: int = 4500, meses: int = 24, semilla: int = 2026) -> pd.DataFrame:
    rng = np.random.default_rng(semilla)
    n = n_por_mes * meses

    mes_idx = np.repeat(np.arange(1, meses + 1), n_por_mes)

    # ---- Factores latentes comunes (generan correlación entre variables) ------
    capacidad = rng.normal(size=n)          # holgura económica
    apalanc = rng.normal(size=n)            # tendencia a endeudarse

    # ---- Demográficas ---------------------------------------------------------
    edad = np.clip(np.round(rng.gamma(shape=9.0, scale=4.4, size=n) + 18 - 10), 18, 78)
    dem_genero = rng.binomial(1, 0.52, size=n)
    antig_laboral = np.clip(np.round(rng.gamma(2.0, 28, size=n) * (0.7 + 0.1 * (edad - 18) / 10) + 6 * capacidad), 0, 360)

    # ---- Externas (buró): ~10 % sin cobertura -> valores vacíos ---------------
    sin_buro = rng.random(n) < 0.10
    uso_linea = np.clip(0.45 + 0.22 * apalanc - 0.06 * capacidad + rng.normal(0, 0.20, n), 0, 1.6)
    uso_linea_prom6 = np.clip(uso_linea + rng.normal(0, 0.05, n), 0, 1.6)      # casi redundante con la anterior
    deuda_ingreso = np.clip(0.55 + 0.30 * apalanc - 0.15 * capacidad + rng.normal(0, 0.25, n), 0, 3.0)
    mora_max_6m = np.clip(np.round(rng.poisson(np.exp(-0.9 + 0.55 * apalanc - 0.15 * capacidad))), 0, 6)
    consultas_3m = rng.poisson(np.exp(0.25 + 0.30 * apalanc))
    n_instituciones = np.clip(np.round(2.2 + 0.9 * apalanc + 0.5 * capacidad + rng.normal(0, 1.0, n)), 0, 12)

    # ---- Comportamiento interno ----------------------------------------------
    meses_compra = np.clip(np.round(rng.binomial(12, np.clip(_logistica(-0.4 + 0.5 * capacidad - 0.2 * apalanc), 0.02, 0.98))), 0, 12)
    sin_compras = meses_compra == 0
    recencia = np.where(sin_compras, np.nan, np.clip(np.round(rng.gamma(1.6, 2.2, n) - 0.15 * meses_compra), 0, 12))
    monto_prom = np.where(sin_compras, np.nan, np.exp(rng.normal(10.6 + 0.25 * capacidad, 0.6, n)))

    # ---- Patrimonio -----------------------------------------------------------
    tiene_inmueble = rng.random(n) < _logistica(-0.9 + 0.9 * capacidad + 0.04 * (edad - 40))
    valor_inmuebles = np.where(tiene_inmueble, np.exp(rng.normal(16.6 + 0.3 * capacidad, 0.7, n)), 0.0)
    n_vehiculos = rng.binomial(3, np.clip(_logistica(-1.0 + 0.55 * capacidad + 0.02 * (edad - 40)), 0.02, 0.9))

    # ---- Contexto: una campaña cuya relación con el riesgo cambia en el tiempo
    ctx_promo = rng.choice(["A", "B", "C"], size=n, p=[0.55, 0.30, 0.15])
    ctx_zona = rng.choice(["norte", "centro", "sur", "oriente"], size=n, p=[0.18, 0.46, 0.22, 0.14])

    # ---- Riesgo "verdadero" (logit) ------------------------------------------
    efecto_promo_B = np.where(mes_idx <= 12, 0.75, -0.45)         # signo que se invierte
    uso_f = np.where(sin_buro, 0.45, uso_linea)
    mora_f = np.where(sin_buro, 0.7, mora_max_6m)
    di_f = np.where(sin_buro, 0.55, deuda_ingreso)
    cons_f = np.where(sin_buro, 1.3, consultas_3m)
    inst_f = np.where(sin_buro, 2.2, n_instituciones)
    rec_f = np.where(sin_compras, 8.0, recencia)

    logit = (
        -2.18
        - 0.030 * (edad - 40) + 0.00045 * (edad - 40) ** 2
        - 0.0035 * np.minimum(antig_laboral, 120)
        + 1.05 * _logistica(5 * (uso_f - 0.75))                    # efecto escalón alrededor de 75 %
        + 0.55 * di_f
        + 0.42 * mora_f
        + 0.45 * uso_f * np.minimum(mora_f, 3) / 3                 # interacción uso x mora
        + 2.00 * ((uso_f > 0.80) & (di_f > 0.90))                  # doble apalancamiento: efecto conjunto
        + 1.30 * ((mora_f >= 2) & (meses_compra <= 4))             # mora reciente y poca relación comercial
        + 0.11 * cons_f
        + 0.04 * inst_f
        - 0.085 * meses_compra
        + 0.045 * rec_f
        - 0.10 * np.log1p(valor_inmuebles / 1e6)
        - 0.15 * n_vehiculos
        + np.where(ctx_promo == "B", efecto_promo_B, 0.0)
        + np.where(ctx_zona == "norte", 0.10, 0.0)
        + 0.35 * dem_genero
        + 0.20 * sin_buro
        + rng.normal(0, 0.35, n)                                   # ruido no explicado
    )
    pd_verdadera = _logistica(logit)
    bad_verdad = (rng.random(n) < pd_verdadera).astype(int)

    # ---- Política vigente simulada --------------------------------------------
    # Regla sencilla y algo ruidosa que usa pocas variables: por eso deja pasar malos
    # y rechaza buenos, que es la razón de ser de un modelo nuevo.
    puntaje_politica = (
        1.0 * (uso_f - 0.45) / 0.3
        + 0.8 * (mora_f - 0.7)
        + 0.4 * (cons_f - 1.3)
        - 0.02 * (edad - 40)
        + rng.normal(0, 1.9, n)
    )
    corte = np.quantile(puntaje_politica, 0.60)                     # aprueba ~60 %
    aprobado = (puntaje_politica <= corte).astype(int)

    df = pd.DataFrame(
        {
            "id": np.arange(1, n + 1),
            "mes_idx": mes_idx,
            "mes_label": ["M%02d" % m for m in mes_idx],
            "dem_edad": edad,
            "dem_genero": dem_genero,
            "dem_antig_laboral_meses": antig_laboral,
            "bur_uso_linea": np.where(sin_buro, np.nan, uso_linea),
            "bur_uso_linea_prom_6m": np.where(sin_buro, np.nan, uso_linea_prom6),
            "bur_deuda_ingreso": np.where(sin_buro, np.nan, deuda_ingreso),
            "bur_mora_max_6m": np.where(sin_buro, np.nan, mora_max_6m),
            "bur_consultas_3m": np.where(sin_buro, np.nan, consultas_3m),
            "bur_n_instituciones": np.where(sin_buro, np.nan, n_instituciones),
            "int_meses_compra_12m": meses_compra,
            "int_recencia_compra": recencia,
            "int_monto_prom_compra": monto_prom,
            "pat_valor_inmuebles": valor_inmuebles,
            "pat_n_vehiculos": n_vehiculos,
            "ctx_promo": ctx_promo,
            "ctx_zona": ctx_zona,
            "aprobado": aprobado,
            "bad_verdad": bad_verdad,
        }
    )
    df["bad"] = np.where(df["aprobado"] == 1, df["bad_verdad"], np.nan)

    return df


if __name__ == "__main__":
    d = simular()
    print(d.shape)
    ap = d[d.aprobado == 1]
    print("aprobación:", round(d.aprobado.mean(), 3))
    print("mora aprobados:", round(ap.bad.mean(), 3), "| mora todos:", round(d.bad_verdad.mean(), 3),
          "| mora rechazados:", round(d[d.aprobado == 0].bad_verdad.mean(), 3))
