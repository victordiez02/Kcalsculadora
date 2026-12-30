"""Calorías recomendadas y reparto de macronutrientes."""

from __future__ import annotations

import pytest

from app.core.calorias import calorias_recomendadas
from app.core.macros import calcular_macros

GET = 2500.0


@pytest.mark.parametrize(
    ("objetivo", "nivel", "agresividad", "diferencia"),
    [
        ("def", "principiante", "muy_baja", -250),
        ("def", "principiante", "muy_alta", -500),
        ("def", "avanzado", "muy_alta", -300),
        ("def", "principiante", "moderada", -366.67),
        ("vol", "principiante", "muy_baja", 250),
        ("vol", "principiante", "moderada", 375),
        ("vol", "avanzado", "muy_alta", 300),
    ],
)
def test_deficit_y_superavit(objetivo, nivel, agresividad, diferencia):
    kcal = calorias_recomendadas(objetivo, nivel, agresividad, GET)

    assert kcal - GET == pytest.approx(diferencia, abs=0.01)


@pytest.mark.parametrize(
    ("enfoque", "get_kcal", "esperado"),
    [
        (None, 2000, 2000),
        ("equilibrio", 2000, 2000),
        ("musculo", 2000, 2100),
        ("grasa", 2000, 1800),
        # El ajuste está limitado a 250 kcal.
        ("grasa", 4000, 3750),
    ],
)
def test_recomposicion(enfoque, get_kcal, esperado):
    kcal = calorias_recomendadas("mant", "principiante", "moderada", get_kcal, enfoque)

    assert kcal == pytest.approx(esperado)


@pytest.mark.parametrize(
    ("sexo", "proteinas", "grasas", "carbohidratos"),
    [("M", 112, 56, 262), ("F", 126, 70, 216.5)],
)
def test_macros_en_definicion(sexo, proteinas, grasas, carbohidratos):
    macros = calcular_macros(70, 65, 2000, "def", sexo)

    assert macros.proteinas == proteinas
    assert macros.grasas == grasas
    assert macros.carbohidratos == carbohidratos


def test_los_carbohidratos_nunca_son_negativos():
    assert calcular_macros(100, 90, 500, "def", "M").carbohidratos == 0
