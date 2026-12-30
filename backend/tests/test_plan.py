"""El orquestador que combina todos los cálculos."""

from __future__ import annotations

import pytest

from app.core.plan import construir_plan

from .conftest import crear_entrada


def mensajes(plan) -> str:
    return " ".join(a.mensaje for a in plan.avisos)


def test_recomposicion_con_grasa_estimada():
    plan = construir_plan(crear_entrada(objetivo="mant"))

    assert plan.grasa_es_estimada
    assert plan.grasa_estimada == 18.6
    assert plan.imc_categoria == "Peso normal"
    assert plan.tmb == 1642.5
    assert plan.calorias_recomendadas == 2546
    assert plan.tipo_ajuste == "mantener"
    assert plan.semanas_necesarias == plan.semanas_minimas == 12
    assert plan.peso_objetivo == 67.48
    assert plan.ganancia_muscular_kg == 1.05
    assert plan.perdida_grasa_kg == 1.13
    assert plan.ajuste_recomendado is None
    assert "Recomposición" in mensajes(plan)


def test_definicion_con_grasa_conocida():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=25))

    assert not plan.grasa_es_estimada
    assert plan.masa_magra == 52.5
    assert plan.calorias_recomendadas == 2179
    assert plan.tipo_ajuste == "reducir"
    assert plan.peso_objetivo == 59.11
    assert plan.semanas_necesarias == 20.7
    assert plan.perdida_grasa_kg == 10.89
    assert plan.ajuste_recomendado is None
    assert plan.detalle.deficit_rango == [250, 500]
    assert plan.detalle.superavit_rango is None


def test_volumen():
    plan = construir_plan(crear_entrada(objetivo="vol", grasa=14))

    assert plan.tipo_ajuste == "aumentar"
    assert plan.calorias_recomendadas > plan.get
    assert plan.peso_objetivo > 70
    assert plan.perdida_grasa_kg == 0
    assert plan.detalle.superavit_rango == [250, 500]
    assert plan.detalle.deficit_rango is None


def test_una_definicion_demasiado_corta_propone_suavizarla():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=12, agresividad="muy_alta"))

    assert plan.semanas_necesarias is not None
    assert plan.semanas_necesarias < plan.semanas_minimas
    assert plan.ajuste_recomendado is not None
    assert plan.ajuste_recomendado.calorias > plan.calorias_recomendadas


@pytest.mark.parametrize("objetivo", ["mant", "def", "vol"])
def test_los_macros_suman_las_calorias(objetivo):
    plan = construir_plan(crear_entrada(objetivo=objetivo, grasa=18))

    m = plan.macros
    kcal = m.proteinas * 4 + m.grasas * 9 + m.carbohidratos * 4
    assert kcal == pytest.approx(plan.calorias_recomendadas, abs=2)


def test_sin_peso_que_perder_no_se_propone_ajuste():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=8))

    assert plan.peso_objetivo == 70
    assert plan.ajuste_recomendado is None


@pytest.mark.parametrize(("objetivo", "grasa"), [("def", 8), ("def", 10), ("vol", 25)])
def test_sin_cambio_de_peso_no_se_promete_musculo(objetivo, grasa):
    plan = construir_plan(crear_entrada(objetivo=objetivo, grasa=grasa))

    assert plan.semanas_necesarias == 0
    assert plan.ganancia_muscular_kg == 0
    assert plan.detalle.peso_objetivo_sin_cambio


@pytest.mark.parametrize(
    ("enfoque", "tipo"),
    [("musculo", "aumentar"), ("equilibrio", "mantener"), ("grasa", "reducir")],
)
def test_la_recomposicion_indica_el_sentido_del_ajuste(enfoque, tipo):
    plan = construir_plan(crear_entrada(objetivo="mant", enfoque_recomp=enfoque))

    assert plan.tipo_ajuste == tipo


@pytest.mark.parametrize("objetivo", ["mant", "def", "vol"])
def test_el_detalle_permite_reproducir_el_peso_objetivo(objetivo):
    plan = construir_plan(crear_entrada(objetivo=objetivo, grasa=17))

    magra_final = plan.masa_magra + plan.detalle.ganancia_proyectada_kg
    assert magra_final / (1 - plan.grasa_objetivo / 100) == pytest.approx(
        plan.peso_objetivo, abs=0.02
    )


def test_el_aviso_de_proteina_coincide_con_los_macros():
    plan = construir_plan(crear_entrada(objetivo="mant", sexo="F"))

    assert f"{plan.detalle.proteina_g_kg} g/kg" in mensajes(plan)
