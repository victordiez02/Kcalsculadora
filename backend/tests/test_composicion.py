"""IMC, % de grasa, masa magra, TMB y GET."""

from __future__ import annotations

import pytest

from app.core.get import calcular_get
from app.core.grasa import estimar_grasa, masa_magra
from app.core.imc import calcular_imc, categoria_imc
from app.core.tmb import calcular_tmb


def test_imc():
    assert calcular_imc(70, 170) == pytest.approx(24.2215, abs=1e-4)


@pytest.mark.parametrize(
    ("imc", "categoria"),
    [
        (18.4, "Bajo peso"),
        (18.5, "Peso normal"),
        (25.0, "Sobrepeso"),
        (30.0, "Obesidad I"),
        (35.0, "Obesidad II"),
        (40.0, "Obesidad III"),
    ],
)
def test_categoria_imc_en_los_limites(imc, categoria):
    assert categoria_imc(imc) == categoria


@pytest.mark.parametrize(("sexo", "esperado"), [("M", 1642.5), ("F", 1476.5)])
def test_tmb_mifflin_st_jeor(sexo, esperado):
    assert calcular_tmb(70, 170, 25, sexo) == pytest.approx(esperado)


def test_get_multiplica_por_la_actividad():
    assert calcular_get(1642.5, 1.55) == pytest.approx(2545.875)


@pytest.mark.parametrize(
    ("sexo", "nivel", "esperado"),
    [
        ("M", "principiante", 18.6),
        ("F", "principiante", 29.4),
        ("M", "intermedio", 16.1),
        ("M", "avanzado", 13.6),
    ],
)
def test_estimacion_de_grasa(sexo, nivel, esperado):
    assert estimar_grasa(70, 170, 25, sexo, nivel) == esperado


def test_la_edad_deja_de_sumar_grasa_a_partir_de_36():
    assert estimar_grasa(70, 170, 60, "M") == estimar_grasa(70, 170, 36, "M")
    assert estimar_grasa(70, 170, 35, "M") < estimar_grasa(70, 170, 36, "M")


@pytest.mark.parametrize(
    ("peso", "altura", "sexo", "esperado"),
    [(40, 195, "M", 5), (200, 140, "F", 50)],
)
def test_la_estimacion_no_da_valores_imposibles(peso, altura, sexo, esperado):
    assert estimar_grasa(peso, altura, 25, sexo) == esperado


def test_masa_magra():
    assert masa_magra(80, 25) == pytest.approx(60)
