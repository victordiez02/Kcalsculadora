"""Ganancia muscular, duración mínima y proyección de la etapa."""

from __future__ import annotations

import pytest

from app import constants
from app.core.ganancia import duracion_minima, ganancia_muscular_semanal
from app.core.proyeccion import ajuste_recomendado, kg_hasta_meta, proyectar


@pytest.mark.parametrize(
    ("objetivo", "sexo", "esperado"),
    [("vol", "M", 1.0), ("vol", "F", 0.8), ("def", "M", 0.28), ("mant", "M", 0.35)],
)
def test_ganancia_muscular_semanal(objetivo, sexo, esperado):
    ganancia = ganancia_muscular_semanal(objetivo, "principiante", "moderada", 1.55, sexo, 25)

    assert ganancia == pytest.approx(esperado / constants.SEMANAS_POR_MES)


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


def test_kg_hasta_la_meta_conserva_la_masa_magra():
    # 60 kg magros al 12 % son 68.2 kg.
    assert kg_hasta_meta(80, 25, "M") == pytest.approx(80 - 60 / 0.88)
    assert kg_hasta_meta(80, 10, "M") == 0


def test_la_definicion_dura_lo_que_marca_el_deficit():
    # 550 kcal/día son 0.5 kg por semana.
    p = proyectar("def", "M", 70, 15, -550, 0.05, 10)

    assert p is not None
    assert p.cambio_semanal == pytest.approx(-0.5)
    assert p.semanas == pytest.approx(kg_hasta_meta(70, 15, "M") / 0.5)
    assert p.grasa_pct == pytest.approx(12, abs=0.5)
    assert not p.parcial


@pytest.mark.parametrize(
    ("ajuste", "semanas", "kg"),
    # Primero limita el tope de 16 semanas; después, el 10 % del peso.
    [(-550, 16, 8), (-1100, 10, 10)],
)
def test_una_definicion_larga_se_queda_en_una_etapa(ajuste, semanas, kg):
    p = proyectar("def", "M", 100, 40, ajuste, 0, 10)

    assert p is not None
    assert p.semanas == pytest.approx(semanas)
    assert p.peso_final == pytest.approx(100 - kg)
    assert p.parcial


@pytest.mark.parametrize(
    ("objetivo", "ajuste"), [("def", -400), ("vol", 300), ("mant", 0), ("mant", -250)]
)
def test_el_cambio_de_peso_es_musculo_mas_grasa(objetivo, ajuste):
    p = proyectar(objetivo, "M", 80, 20, ajuste, 0.1, 12)

    assert p is not None
    assert p.peso_final - 80 == pytest.approx(p.musculo + p.grasa)
    assert p.peso_final - 80 == pytest.approx(ajuste * 7 * p.semanas / 7700)


def test_en_volumen_no_se_gana_mas_musculo_que_peso():
    p = proyectar("vol", "M", 70, 14, 110, 0.25, 16)

    assert p is not None
    assert p.musculo == pytest.approx(1.6)
    assert p.grasa == 0


@pytest.mark.parametrize(("objetivo", "grasa", "ajuste"), [("def", 11, -400), ("vol", 15, 0)])
def test_sin_etapa_que_planificar(objetivo, grasa, ajuste):
    assert proyectar(objetivo, "M", 70, grasa, ajuste, 0.1, 12) is None


def test_una_definicion_corta_propone_un_deficit_menor():
    p = proyectar("def", "M", 70, 14, -550, 0, 10)
    assert p is not None
    ajuste = ajuste_recomendado("def", "M", p, 10, 2500, -550, 70)

    assert ajuste is not None
    # Se pierde lo mismo, pero en 10 semanas.
    assert ajuste.gramos_por_semana * 10 == pytest.approx((70 - p.peso_final) * 1000, abs=10)
    assert 2500 - 550 < ajuste.calorias < 2500


def test_sin_ajuste_recomendado():
    larga = proyectar("def", "M", 100, 40, -550, 0, 10)

    assert ajuste_recomendado("def", "M", larga, 10, 2500, -550, 100) is None
    assert ajuste_recomendado("def", "M", None, 10, 2500, 0, 100) is None
