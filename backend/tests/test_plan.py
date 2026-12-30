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
    assert plan.semanas_necesarias == 12
    # Sin déficit el peso no cambia: se gana tanto músculo como grasa se pierde.
    assert plan.peso_objetivo == 70
    assert plan.ganancia_muscular_kg == plan.perdida_grasa_kg == 0.97
    assert "Recomposición" in mensajes(plan)


def test_definicion_por_etapas():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=25))

    assert not plan.grasa_es_estimada
    assert plan.tipo_ajuste == "reducir"
    assert plan.semanas_necesarias == 16
    assert 63 < plan.peso_objetivo < 70
    assert plan.grasa_objetivo > 12
    assert "primera etapa" in mensajes(plan)


def test_volumen():
    plan = construir_plan(crear_entrada(objetivo="vol", grasa=14))

    assert plan.tipo_ajuste == "aumentar"
    assert plan.semanas_necesarias == plan.semanas_minimas == 16
    assert plan.ganancia_grasa_kg > 0
    assert plan.peso_objetivo - 70 == pytest.approx(
        plan.ganancia_muscular_kg + plan.ganancia_grasa_kg, abs=0.02
    )


def test_una_definicion_demasiado_corta_propone_suavizarla():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=13.5, agresividad="muy_alta"))

    assert plan.semanas_necesarias is not None
    assert plan.semanas_necesarias < plan.semanas_minimas
    assert plan.ajuste_recomendado is not None
    assert plan.ajuste_recomendado.calorias > plan.calorias_recomendadas


def test_sin_grasa_que_perder_no_se_planifica_etapa():
    plan = construir_plan(crear_entrada(objetivo="def", grasa=11))

    assert plan.semanas_necesarias is None
    assert plan.peso_objetivo == 70
    assert plan.ganancia_muscular_kg == 0
    assert plan.ajuste_recomendado is None


@pytest.mark.parametrize("objetivo", ["mant", "def", "vol"])
def test_los_macros_suman_las_calorias(objetivo):
    plan = construir_plan(crear_entrada(objetivo=objetivo, grasa=18))

    m = plan.macros
    kcal = m.proteinas * 4 + m.grasas * 9 + m.carbohidratos * 4
    assert kcal == pytest.approx(plan.calorias_recomendadas, abs=2)


@pytest.mark.parametrize(
    ("enfoque", "tipo"),
    [("musculo", "aumentar"), ("equilibrio", "mantener"), ("grasa", "reducir")],
)
def test_la_recomposicion_indica_el_sentido_del_ajuste(enfoque, tipo):
    plan = construir_plan(crear_entrada(objetivo="mant", enfoque_recomp=enfoque))

    assert plan.tipo_ajuste == tipo


def test_el_aviso_de_proteina_coincide_con_los_macros():
    plan = construir_plan(crear_entrada(objetivo="mant", sexo="F"))

    assert f"{plan.detalle.proteina_g_kg} g/kg" in mensajes(plan)


@pytest.mark.parametrize(
    ("cambios", "texto"),
    [
        ({"objetivo": "def", "grasa": 11}, "% de grasa ya es bajo"),
        ({"objetivo": "def", "grasa": 25, "edad": 16}, "menores de 18"),
        ({"objetivo": "def", "grasa": 25, "peso": 50}, "bajo peso"),
        ({"objetivo": "mant", "enfoque_recomp": "grasa", "grasa": 25, "edad": 16}, "menores de 18"),
        ({"objetivo": "vol", "grasa": 25}, "alto para un volumen"),
    ],
)
def test_si_el_objetivo_no_conviene_se_mantienen_las_calorias(cambios, texto):
    plan = construir_plan(crear_entrada(**cambios))

    assert plan.calorias_recomendadas == round(plan.get)
    assert plan.tipo_ajuste == "mantener"
    [aviso] = plan.avisos
    assert aviso.nivel == "danger"
    assert texto in aviso.mensaje


def test_el_deficit_se_recorta_en_el_minimo_seguro():
    persona = {"peso": 50, "altura": 155, "edad": 45, "sexo": "F", "actividad": 1.2}
    plan = construir_plan(crear_entrada(**persona, objetivo="def", agresividad="muy_alta"))

    assert plan.calorias_recomendadas == 1200
    assert plan.detalle.deficit_limitado
    assert "mínimo seguro de 1200 kcal" in mensajes(plan)


def test_la_definicion_no_termina_en_bajo_peso():
    plan = construir_plan(crear_entrada(peso=55, sexo="F", grasa=35, objetivo="def"))

    assert plan.peso_objetivo == pytest.approx(18.5 * 1.7**2, abs=0.01)


def test_volumen_con_grasa_algo_alta_avisa_pero_se_permite():
    plan = construir_plan(crear_entrada(sexo="F", grasa=24, objetivo="vol"))

    assert plan.tipo_ajuste == "aumentar"
    assert [a.nivel for a in plan.avisos] == ["warning"]


def test_una_grasa_estimada_alta_avisa_pero_no_impide_el_volumen():
    # 19.1 % estimado, por encima del tope del 19 %.
    estimada = construir_plan(crear_entrada(objetivo="vol", edad=27))
    medida = construir_plan(crear_entrada(objetivo="vol", edad=27, grasa=19.1))

    assert estimada.grasa_estimada == 19.1
    assert estimada.tipo_ajuste == "aumentar"
    assert [a.nivel for a in estimada.avisos] == ["warning"]
    assert "Es una estimación" in mensajes(estimada)
    assert medida.tipo_ajuste == "mantener"


def test_una_grasa_estimada_baja_avisa_pero_no_impide_la_definicion():
    persona = {"objetivo": "def", "nivel": "avanzado", "peso": 64}
    estimada = construir_plan(crear_entrada(**persona))
    medida = construir_plan(crear_entrada(**persona, grasa=estimada.grasa_estimada))

    assert estimada.grasa_estimada <= 12
    assert estimada.tipo_ajuste == "reducir"
    assert [a.nivel for a in estimada.avisos] == ["warning"]
    assert estimada.semanas_necesarias is not None
    assert 0 < estimada.semanas_necesarias <= estimada.semanas_minimas
    assert estimada.grasa_objetivo > 5
    assert medida.tipo_ajuste == "mantener"


@pytest.mark.parametrize("cambios", [{"edad": 16}, {"peso": 50}])
def test_la_edad_y_el_bajo_peso_bloquean_aunque_la_grasa_sea_estimada(cambios):
    plan = construir_plan(crear_entrada(objetivo="def", **cambios))

    assert plan.tipo_ajuste == "mantener"
