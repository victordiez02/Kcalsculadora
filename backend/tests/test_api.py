"""Endpoints HTTP."""

from __future__ import annotations

import pytest
from fastapi.testclient import TestClient

from app.main import app

from .conftest import ORIGEN_PERMITIDO

client = TestClient(app)


def test_la_raiz_lleva_a_la_documentacion():
    respuesta = client.get("/", follow_redirects=False)

    assert respuesta.status_code == 307
    assert respuesta.headers["location"] == "/docs"


def test_health():
    assert client.get("/health").json() == {"status": "ok"}


def test_config_expone_los_catalogos():
    datos = client.get("/config").json()

    assert datos["actividad_mifflin"]["moderada"] == 1.55
    assert datos["limites"]["peso"] == [30, 200]


def test_plan(persona):
    respuesta = client.post("/plan", json={**persona, "objetivo": "def", "grasa": 25})

    assert respuesta.status_code == 200
    assert respuesta.json()["calorias_recomendadas"] == 2100


@pytest.mark.parametrize(
    ("campo", "valor"),
    [
        ("peso", 29),
        ("peso", 201),
        ("altura", 99),
        ("edad", 13),
        ("grasa", 51),
        ("actividad", 0),
        ("actividad", 5),
    ],
)
def test_plan_rechaza_valores_fuera_de_rango(persona, campo, valor):
    respuesta = client.post("/plan", json={**persona, campo: valor})

    assert respuesta.status_code == 422
    [error] = respuesta.json()["detalle"]
    assert error["campo"] == campo
    assert error["error"].startswith(("El ", "La "))
    assert "debe estar entre" in error["error"]


def test_plan_indica_los_campos_que_faltan():
    respuesta = client.post("/plan", json={})

    campos = {e["campo"] for e in respuesta.json()["detalle"]}
    assert campos == {"peso", "altura", "edad", "sexo", "actividad"}


@pytest.mark.parametrize(
    ("ruta", "cuerpo", "esperado"),
    [
        (
            "grasa",
            {"peso": 70, "altura": 170, "edad": 25, "sexo": "M"},
            {"grasa_estimada": 18.6, "masa_magra": 56.98},
        ),
        ("tmb", {"peso": 70, "altura": 170, "edad": 25, "sexo": "M"}, {"tmb": 1642.5}),
        ("get", {"tmb": 1600, "actividad": 1.5}, {"get": 2400.0}),
        ("imc", {"peso": 70, "altura": 170}, {"imc": 24.22, "categoria": "Peso normal"}),
        (
            "calorias",
            {"objetivo": "def", "nivel": "principiante", "agresividad": "muy_alta", "get": 2500},
            {"calorias_recomendadas": 1875, "ajuste_calorico": 625, "tipo_ajuste": "reducir"},
        ),
        (
            "calorias",
            {"objetivo": "mant", "nivel": "principiante", "get": 2000, "enfoque_recomp": "grasa"},
            {"calorias_recomendadas": 1800, "ajuste_calorico": 200, "tipo_ajuste": "reducir"},
        ),
        (
            "macros",
            {"peso": 70, "calorias": 2000, "objetivo": "def", "sexo": "M"},
            {"proteinas": 140, "grasas": 56, "carbohidratos": 234},
        ),
        (
            "proyeccion",
            {"objetivo": "vol", "sexo": "M", "peso": 70, "grasa": 15, "ajuste_kcal": 330}
            | {"ganancia_semanal": 0.2, "semanas": 10},
            {
                "semanas": 10,
                "peso_final": 73,
                "musculo_kg": 2,
                "grasa_kg": 1,
                "grasa_pct": 15.8,
            },
        ),
        (
            "proyeccion",
            {"objetivo": "def", "sexo": "M", "peso": 70, "grasa": 10, "ajuste_kcal": -400},
            None,
        ),
    ],
)
def test_calculos_atomicos(ruta, cuerpo, esperado):
    respuesta = client.post(f"/calc/{ruta}", json=cuerpo)

    assert respuesta.status_code == 200
    assert respuesta.json() == esperado


def test_duracion_minima():
    parametros = {"objetivo": "def", "nivel": "avanzado", "grasa": 20, "sexo": "M"}

    respuesta = client.get("/calc/duracion-minima", params=parametros)

    assert respuesta.json() == {"semanas_minimas": 8}


def test_ganancia_muscular_semanal():
    parametros = {
        "objetivo": "vol",
        "nivel": "principiante",
        "agresividad": "moderada",
        "actividad": 1.55,
        "sexo": "M",
        "edad": 25,
    }

    respuesta = client.get("/calc/ganancia-muscular-semanal", params=parametros)

    assert respuesta.json() == {"kg_por_semana": 0.2299}


def test_avisos():
    respuesta = client.get("/calc/avisos", params={"objetivo": "def", "sexo": "M", "grasa": 8})

    niveles = [a["nivel"] for a in respuesta.json()["avisos"]]
    assert niveles == ["danger"]


@pytest.mark.parametrize(
    ("origen", "permitido"),
    [(ORIGEN_PERMITIDO, ORIGEN_PERMITIDO), ("https://otro.example", None)],
)
def test_cors(origen, permitido):
    respuesta = client.options(
        "/plan", headers={"Origin": origen, "Access-Control-Request-Method": "POST"}
    )

    assert respuesta.headers.get("access-control-allow-origin") == permitido
