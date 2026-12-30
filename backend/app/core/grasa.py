"""Estimación de % grasa corporal (Deurenberg + variante >36 años)."""

from __future__ import annotations

from .. import constants
from ..schemas import Nivel, Sexo
from .imc import calcular_imc


def grasa_deurenberg(
    peso: float,
    altura_cm: float,
    edad: int,
    sexo: Sexo,
    nivel: Nivel = "principiante",
) -> float:
    """Resultado directo de la fórmula, sin acotar."""
    imc = calcular_imc(peso, altura_cm)
    sexo_val = 1 if sexo == "M" else 0
    # Clamp de edad: se evita que el término crezca sin límite en personas mayores
    edad_efectiva = min(edad, constants.GRASA_AJUSTE_EDAD_LIMITE)
    grasa = (
        constants.GRASA_IMC_COEF * imc
        + constants.GRASA_EDAD_COEF * edad_efectiva
        - constants.GRASA_SEXO_COEF * sexo_val
        - constants.GRASA_CONST
    )
    # Se ajusta por nivel de entrenamiento
    grasa -= constants.GRASA_AJUSTE_NIVEL[nivel]
    return round(grasa, 1)


def estimar_grasa(
    peso: float,
    altura_cm: float,
    edad: int,
    sexo: Sexo,
    nivel: Nivel = "principiante",
) -> float:
    """Con IMC extremos la fórmula da valores imposibles (negativos o de más
    del 100 %): se acota al mismo rango que se admite como entrada."""
    minimo, maximo = constants.LIMITES["grasa"]
    return float(min(max(grasa_deurenberg(peso, altura_cm, edad, sexo, nivel), minimo), maximo))


def masa_magra(peso: float, grasa_pct: float) -> float:
    return peso * (1 - grasa_pct / 100)
