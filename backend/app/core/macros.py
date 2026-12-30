"""Distribución de macronutrientes."""

from __future__ import annotations

from .. import constants
from ..schemas import Macros, Objetivo, Sexo

_PROTEINA_G_KG = {
    "def": constants.PROTEINA_DEF_G_KG,
    "vol": constants.PROTEINA_VOL_G_KG,
    "mant": constants.PROTEINA_MANT_G_KG,
}
_GRASA_G_KG = {
    "def": constants.GRASA_DEF_G_KG,
    "vol": constants.GRASA_VOL_G_KG,
    "mant": constants.GRASA_MANT_G_KG,
}


def macros_g_kg(objetivo: Objetivo, sexo: Sexo) -> tuple[float, float]:
    """Devuelve (proteína g/kg, grasa g/kg) para el objetivo y sexo dados."""
    return _PROTEINA_G_KG[objetivo][sexo], _GRASA_G_KG[objetivo][sexo]


def peso_referencia(peso: float, altura_cm: float) -> float:
    """Peso sobre el que se aplican los g/kg. Con IMC > 25 es el peso ajustado,
    para que la grasa sobrante no dispare la proteína y las grasas."""
    ideal = constants.IMC_PESO_IDEAL * (altura_cm / 100) ** 2
    if peso <= ideal:
        return peso
    return ideal + constants.FACTOR_PESO_AJUSTADO * (peso - ideal)


def calcular_macros(
    peso: float,
    calorias: float,
    objetivo: Objetivo,
    sexo: Sexo,
) -> Macros:
    prot_kg, gra_kg = macros_g_kg(objetivo, sexo)
    proteinas = peso * prot_kg
    grasas = peso * gra_kg
    kcal_prot = proteinas * constants.KCAL_POR_G_PROTEINA
    kcal_gra = grasas * constants.KCAL_POR_G_GRASA
    carbohidratos = max(0.0, (calorias - kcal_prot - kcal_gra) / constants.KCAL_POR_G_CARBO)
    return Macros(
        proteinas=round(proteinas, 1),
        grasas=round(grasas, 1),
        carbohidratos=round(carbohidratos, 1),
    )
