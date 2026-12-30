"""Calorías recomendadas según objetivo, nivel y agresividad."""

from __future__ import annotations

from .. import constants
from ..schemas import Agresividad, EnfoqueRecomp, Nivel, Objetivo, TipoAjuste


def calorias_recomendadas(
    objetivo: Objetivo,
    nivel: Nivel,
    agresividad: Agresividad,
    get_kcal: float,
    enfoque_recomp: EnfoqueRecomp | None = None,
) -> float:
    if objetivo == "mant":
        pct = constants.RECOMP_AJUSTE_PCT_GET[enfoque_recomp or "equilibrio"]
        if pct == 0:
            return get_kcal
        ajuste = max(
            -constants.RECOMP_AJUSTE_MAX_KCAL, min(pct * get_kcal, constants.RECOMP_AJUSTE_MAX_KCAL)
        )
        return get_kcal + ajuste

    agr_val = constants.AGRESIVIDAD[agresividad]
    # Mapeo lineal de agresividad [0.25, 1] -> [lo, hi]
    factor_lineal = (agr_val - 0.25) / 0.75

    if objetivo == "def":
        lo, hi = constants.DEFICIT_POR_NIVEL[nivel]
        return get_kcal - (lo + (hi - lo) * factor_lineal)

    # vol — usa una curva ya tabulada en vez del mapeo lineal
    lo, hi = constants.SUPERAVIT_POR_NIVEL[nivel]
    factor = constants.AJUSTE_AGRESIVIDAD_VOL_SUPERAVIT[agr_val]
    return get_kcal + lo + (hi - lo) * factor


def tipo_ajuste(calorias: float, get_kcal: float) -> TipoAjuste:
    """Sentido del ajuste. Depende de las calorías y no del objetivo: una
    recomposición también puede llevar un ligero déficit o superávit."""
    if calorias < get_kcal:
        return "reducir"
    if calorias > get_kcal:
        return "aumentar"
    return "mantener"
