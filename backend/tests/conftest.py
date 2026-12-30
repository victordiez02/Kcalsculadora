from __future__ import annotations

import os
from typing import Any

import pytest

from app.schemas import CalculoInput

# app.main exige la variable al importarse; se fija para no depender del entorno.
ORIGEN_PERMITIDO = "http://localhost:5173"
os.environ["ALLOWED_ORIGINS"] = ORIGEN_PERMITIDO

# Hombre, 70 kg, 170 cm, 25 años: IMC 24.22, TMB 1642.5, GET 2545.875.
PERSONA: dict[str, Any] = {
    "peso": 70,
    "altura": 170,
    "edad": 25,
    "sexo": "M",
    "nivel": "principiante",
    "actividad": 1.55,
}


@pytest.fixture
def persona() -> dict[str, Any]:
    return dict(PERSONA)


def crear_entrada(**cambios: Any) -> CalculoInput:
    return CalculoInput(**{**PERSONA, **cambios})
