"""Calorías recomendadas según objetivo, nivel y agresividad."""

from __future__ import annotations

from .. import constants
from ..schemas import Agresividad, EnfoqueRecomp, Nivel, Objetivo, Sexo, TipoAjuste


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

    ritmo = constants.AGRESIVIDAD[agresividad]
    if objetivo == "def":
        lo, hi = constants.DEFICIT_PCT_GET
        return get_kcal * (1 - (lo + (hi - lo) * ritmo))
    lo, hi = constants.SUPERAVIT_PCT_GET[nivel]
    return get_kcal * (1 + (lo + (hi - lo) * ritmo))


def kcal_minimas(tmb: float, sexo: Sexo) -> float:
    return max(tmb, constants.KCAL_MINIMAS[sexo])


def limitar_deficit(calorias: float, get_kcal: float, tmb: float, sexo: Sexo) -> float:
    """Recorta el déficit para no bajar del mínimo seguro. Si el propio GET ya
    está por debajo de ese mínimo, no deja déficit."""
    return max(calorias, min(get_kcal, kcal_minimas(tmb, sexo)))


def tipo_ajuste(calorias: float, get_kcal: float) -> TipoAjuste:
    """Sentido del ajuste. Depende de las calorías y no del objetivo: una
    recomposición también puede llevar un ligero déficit o superávit."""
    if calorias < get_kcal:
        return "reducir"
    if calorias > get_kcal:
        return "aumentar"
    return "mantener"
