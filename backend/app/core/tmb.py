"""Tasa Metabólica Basal — fórmula de Mifflin-St Jeor."""

from __future__ import annotations

from .. import constants
from ..schemas import Sexo


def calcular_tmb(peso: float, altura_cm: float, edad: int, sexo: Sexo) -> float:
    offset = constants.TMB_OFFSET_HOMBRE if sexo == "M" else constants.TMB_OFFSET_MUJER
    return (
        constants.TMB_PESO * peso
        + constants.TMB_ALTURA * altura_cm
        - constants.TMB_EDAD * edad
        + offset
    )
