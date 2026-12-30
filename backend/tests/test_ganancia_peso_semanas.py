"""Ganancia muscular, duración mínima, peso objetivo y semanas."""

from __future__ import annotations

import pytest

from app import constants
from app.core.ganancia import duracion_minima, ganancia_muscular_semanal
from app.core.peso_objetivo import calcular_peso_objetivo
from app.core.semanas import ajuste_recomendado, calcular_semanas


@pytest.mark.parametrize(
    ("objetivo", "sexo", "esperado"),
    [("vol", "M", 0.25), ("vol", "F", 0.2), ("def", "M", 0.07), ("mant", "M", 0.0875)],
)
def test_ganancia_muscular_semanal(objetivo, sexo, esperado):
    ganancia = ganancia_muscular_semanal(objetivo, "principiante", "moderada", 1.55, sexo, 25)

    assert ganancia == pytest.approx(esperado)


@pytest.mark.parametrize(
    ("edad", "factor"),
    [(17, 0.8), (30, 1.0), (35, 0.95), (40, 0.9), (45, 0.8), (55, 0.6), (65, 0.45), (90, 0.3)],
)
def test_factor_de_ganancia_por_edad(edad, factor):
    assert constants.multiplicador_ganancia_edad(edad) == pytest.approx(factor)


def test_la_ganancia_nunca_mejora_con_la_edad():
    factores = [constants.multiplicador_ganancia_edad(edad) for edad in range(18, 101)]

    assert factores == sorted(factores, reverse=True)


@pytest.mark.parametrize(
    ("objetivo", "grasa", "sexo", "semanas"),
    [
        ("mant", 20, "M", 12),
        ("def", 20, "M", 10),
        ("vol", 12, "M", 16),
        ("vol", 11, "M", 18),
        ("vol", 19, "F", 18),
    ],
)
def test_duracion_minima(objetivo, grasa, sexo, semanas):
    assert duracion_minima(objetivo, "principiante", grasa, sexo) == semanas


def test_peso_objetivo_conserva_la_masa_magra():
    # (57 kg magros + 1 ganado) al 10 % de grasa.
    peso = calcular_peso_objetivo(72, 57, 1, "def", "M", 20)

    assert peso == pytest.approx(58 / 0.9)


@pytest.mark.parametrize(("objetivo", "grasa"), [("def", 9), ("vol", 20)])
def test_peso_objetivo_no_cambia_fuera_de_rango(objetivo, grasa):
    assert calcular_peso_objetivo(72, 60, 1, objetivo, "M", grasa) == 72


def test_una_definicion_nunca_apunta_por_encima_del_peso_actual():
    # (63 kg magros + 0.7 ganados) al 10 % serían 70.8 kg.
    assert calcular_peso_objetivo(70, 63, 0.7, "def", "M", 10) == 70


def test_semanas_necesarias():
    # 5 kg * 7700 kcal / (500 kcal * 7 días * 1.5) * 0.95
    semanas = calcular_semanas("def", "moderada", 75, 70, 2000, 2500)

    assert semanas == pytest.approx(6.967, abs=0.001)


@pytest.mark.parametrize(("objetivo", "calorias"), [("mant", 2000), ("def", 2500)])
def test_semanas_sin_calcular(objetivo, calorias):
    assert calcular_semanas(objetivo, "moderada", 75, 70, calorias, 2500) is None


@pytest.mark.parametrize(
    ("objetivo", "agresividad", "semanas", "kcal"),
    [
        ("def", "moderada", 5, 2170),
        ("vol", "moderada", 5, 1830),
        # El extra por semanas está limitado a 5.
        ("def", "moderada", 1, 2200),
        ("def", "muy_alta", 5, 2140),
    ],
)
def test_ajuste_recomendado_suaviza_planes_cortos(objetivo, agresividad, semanas, kcal):
    ajuste = ajuste_recomendado(objetivo, agresividad, semanas, 10, 2000, 2500, 75, 70, "M")

    assert ajuste is not None
    assert ajuste.calorias == kcal
    assert ajuste.semanas_minimas == 10
    assert ajuste.gramos_por_semana == 500


@pytest.mark.parametrize(("objetivo", "calorias"), [("def", 2400), ("vol", 2600)])
def test_el_ajuste_recomendado_no_invierte_el_plan(objetivo, calorias):
    # Con solo 100 kcal de margen, el recorte se limita a lo que basta para 10 semanas.
    ajuste = ajuste_recomendado(objetivo, "muy_baja", 5, 10, calorias, 2500, 75, 70, "M")

    assert ajuste is not None
    assert ajuste.calorias == (2450 if objetivo == "def" else 2550)


@pytest.mark.parametrize(("objetivo", "semanas"), [("mant", 5), ("def", None), ("def", 10)])
def test_sin_ajuste_recomendado(objetivo, semanas):
    assert ajuste_recomendado(objetivo, "moderada", semanas, 10, 2000, 2500, 75, 70, "M") is None
