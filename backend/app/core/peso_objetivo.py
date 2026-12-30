"""Cálculo del peso objetivo."""

from __future__ import annotations

from .. import constants
from ..schemas import Objetivo, Sexo


def calcular_peso_objetivo(
    peso: float,
    masa_magra: float,
    incremento_masa_magra: float,
    objetivo: Objetivo,
    sexo: Sexo,
    grasa_pct: float,
) -> float:
    # Si el % graso está fuera del rango razonable para el objetivo,
    # se devuelve el peso actual sin cambios.
    if objetivo == "def" and grasa_pct < constants.GRASA_DEF_LIMITE_ADVERTENCIA[sexo]:
        return peso
    if objetivo == "vol" and grasa_pct > constants.GRASA_OBJ_VOL[sexo]:
        return peso

    grasa_meta = constants.GRASA_OBJ_POR_OBJETIVO[objetivo][sexo] / 100
    objetivo_kg = (masa_magra + incremento_masa_magra) / (1 - grasa_meta)
    # Muy cerca de la meta, el músculo ganado puede pesar más que la grasa por
    # perder: una definición nunca debe apuntar por encima del peso actual.
    return min(peso, objetivo_kg) if objetivo == "def" else objetivo_kg
