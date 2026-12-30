"""IMC y categorización."""

from __future__ import annotations

from .. import constants


def calcular_imc(peso: float, altura_cm: float) -> float:
    return peso / (altura_cm / 100) ** 2


def categoria_imc(imc: float) -> str:
    for tope, nombre in constants.IMC_CATEGORIAS:
        if imc < tope:
            return nombre
    return constants.IMC_CATEGORIAS[-1][1]
