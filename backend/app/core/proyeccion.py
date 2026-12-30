"""Proyección de la etapa: duración, peso final y composición corporal.

Todo sale del balance energético, así que las cifras siempre cuadran entre sí:
    cambio de peso = ajuste diario * 7 * semanas / 7700
    cambio de grasa = cambio de peso - músculo ganado
"""

from __future__ import annotations

from dataclasses import dataclass

from .. import constants
from ..schemas import AjusteRecomendado, Objetivo, Sexo
from .grasa import masa_magra
from .macros import calcular_macros


@dataclass(frozen=True)
class Proyeccion:
    semanas: float
    cambio_semanal: float  # kg/semana, negativo si se pierde peso
    peso_final: float
    musculo: float
    grasa: float  # kg, negativo si se pierde grasa
    grasa_pct: float
    # En definición: la etapa termina antes de llegar a la meta de grasa.
    parcial: bool = False


def limites_definicion(
    sexo: Sexo, grasa_pct: float, grasa_estimada: bool, semanas_min: int
) -> tuple[float, int]:
    """(meta de % de grasa, semanas máximas). Si una estimación ya está en la meta
    normal, se permite una etapa corta sin bajar del mínimo del rango atlético."""
    if grasa_estimada and grasa_pct <= constants.GRASA_META_DEF[sexo]:
        return constants.GRASA_MIN_DEF[sexo], semanas_min
    return constants.GRASA_META_DEF[sexo], constants.DURACION_MAX_DEF


def kg_hasta_meta(peso: float, grasa_pct: float, meta_pct: float) -> float:
    """Peso que sobra para llegar a la meta de grasa conservando la masa magra."""
    return max(0.0, peso - masa_magra(peso, grasa_pct) / (1 - meta_pct / 100))


def proyectar(
    objetivo: Objetivo,
    sexo: Sexo,
    peso: float,
    grasa_pct: float,
    ajuste_kcal: float,
    ganancia_semanal: float,
    semanas_recomendadas: int,
    peso_minimo: float = 0,
    grasa_estimada: bool = False,
) -> Proyeccion | None:
    """Devuelve None si no hay etapa que planificar (toca mantener el peso)."""
    if objetivo != "mant" and ajuste_kcal == 0:
        return None

    cambio_semanal = ajuste_kcal * 7 / constants.KCAL_POR_KG_GRASA
    semanas = float(semanas_recomendadas)
    parcial = False
    if objetivo == "def":
        meta, semanas_max = limites_definicion(
            sexo, grasa_pct, grasa_estimada, semanas_recomendadas
        )
        hasta_meta = min(kg_hasta_meta(peso, grasa_pct, meta), peso - peso_minimo)
        if hasta_meta <= 0:
            return None
        kg = min(hasta_meta, constants.PERDIDA_MAX_ETAPA * peso)
        semanas = min(kg / abs(cambio_semanal), semanas_max)
        parcial = (
            grasa_pct > constants.GRASA_META_DEF[sexo]
            and abs(cambio_semanal) * semanas < hasta_meta - 0.01
        )

    cambio = cambio_semanal * semanas
    musculo = ganancia_semanal * semanas
    if objetivo == "vol":
        # No se puede ganar más músculo que peso.
        musculo = min(musculo, cambio)
    grasa = cambio - musculo
    grasa_final = peso * grasa_pct / 100 + grasa
    return Proyeccion(
        semanas=semanas,
        cambio_semanal=cambio_semanal,
        peso_final=peso + cambio,
        musculo=musculo,
        grasa=grasa,
        grasa_pct=grasa_final / (peso + cambio) * 100,
        parcial=parcial,
    )


def ajuste_recomendado(
    objetivo: Objetivo,
    sexo: Sexo,
    proyeccion: Proyeccion | None,
    semanas_min: int,
    get_kcal: float,
    ajuste_kcal: float,
    peso_macros: float,
) -> AjusteRecomendado | None:
    """Si una definición dura menos del mínimo, propone el déficit con el que
    se pierde lo mismo en ese mínimo de semanas."""
    if objetivo != "def" or proyeccion is None or proyeccion.semanas >= semanas_min:
        return None

    deficit = abs(ajuste_kcal) * proyeccion.semanas / semanas_min
    calorias = get_kcal - deficit
    return AjusteRecomendado(
        calorias=round(calorias, 0),
        macros=calcular_macros(peso_macros, calorias, objetivo, sexo),
        semanas_minimas=semanas_min,
        delta_kcal_dia=round(deficit, 0),
        gramos_por_semana=round(deficit * 7 / constants.KCAL_POR_KG_GRASA * 1000, 0),
        motivo="Te queda poco que perder: puedes hacerlo más despacio, con un déficit menor.",
    )
