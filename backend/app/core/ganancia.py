"""Ganancia muscular esperada y duración mínima recomendada."""

from __future__ import annotations

from .. import constants
from ..schemas import Agresividad, Nivel, Objetivo, Sexo


def ganancia_muscular_semanal(
    objetivo: Objetivo,
    nivel: Nivel,
    agresividad: Agresividad,
    actividad: float,
    sexo: Sexo,
    edad: int,
) -> float:
    agr_val = constants.AGRESIVIDAD[agresividad]
    if objetivo == "vol":
        base = constants.GANANCIA_MENSUAL_VOL[nivel]
        aj_agr = constants.AJUSTE_GANANCIA_VOL_AGRESIVIDAD[agr_val]
        aj_act = constants.ajuste_actividad_vol(actividad)
    elif objetivo == "def":
        base = constants.GANANCIA_MENSUAL_DEF[nivel]
        aj_agr = constants.AJUSTE_GANANCIA_DEF_AGRESIVIDAD[agr_val]
        aj_act = constants.ajuste_actividad_def(actividad)
    else:
        # Recomposición: usa la curva de definición (crecimiento en balance
        # casi neutro), sin penalización por agresividad (oculta en UI).
        base = constants.GANANCIA_MENSUAL_DEF[nivel]
        aj_agr = 1.0
        aj_act = constants.ajuste_actividad_def(actividad)

    semanal = (base / constants.SEMANAS_POR_MES) * aj_agr * aj_act
    factor_sexo = (
        constants.FACTOR_GANANCIA_SEXO_HOMBRE
        if sexo == "M"
        else constants.FACTOR_GANANCIA_SEXO_MUJER
    )
    return semanal * factor_sexo * constants.multiplicador_ganancia_edad(edad)


def duracion_minima(objetivo: Objetivo, nivel: Nivel, grasa_pct: float, sexo: Sexo) -> int:
    if objetivo == "mant":
        return constants.DURACION_MIN_RECOMP
    if objetivo == "def":
        return constants.DURACION_MIN_DEF[nivel]
    base = constants.DURACION_MIN_VOL[nivel]
    if (sexo == "M" and grasa_pct < constants.GRASA_BAJA_VOL["M"]) or (
        sexo == "F" and grasa_pct < constants.GRASA_BAJA_VOL["F"]
    ):
        base += constants.EXTENSION_VOL_GRASA_BAJA_SEMANAS
    return base
