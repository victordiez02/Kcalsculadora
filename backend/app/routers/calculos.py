"""Endpoints atómicos: un router por cálculo."""

from __future__ import annotations

from fastapi import APIRouter

from ..core.avisos import avisos as fn_avisos
from ..core.calorias import calorias_recomendadas, limitar_deficit, tipo_ajuste
from ..core.ganancia import duracion_minima, ganancia_muscular_semanal
from ..core.get import calcular_get
from ..core.grasa import estimar_grasa, masa_magra
from ..core.imc import calcular_imc, categoria_imc
from ..core.macros import calcular_macros, peso_referencia
from ..core.proyeccion import proyectar
from ..core.tmb import calcular_tmb
from ..schemas import (
    Agresividad,
    Aviso,
    CaloriasInput,
    CaloriasOutput,
    GetInput,
    GetOutput,
    GrasaInput,
    GrasaOutput,
    ImcInput,
    ImcOutput,
    Macros,
    MacrosInput,
    Nivel,
    Objetivo,
    ProyeccionInput,
    ProyeccionOutput,
    Sexo,
    TmbInput,
    TmbOutput,
)

router = APIRouter(prefix="/calc", tags=["cálculos atómicos"])


@router.post("/grasa", response_model=GrasaOutput)
def grasa(data: GrasaInput) -> GrasaOutput:
    g = estimar_grasa(data.peso, data.altura, data.edad, data.sexo, data.nivel)
    return GrasaOutput(grasa_estimada=g, masa_magra=round(masa_magra(data.peso, g), 2))


@router.post("/tmb", response_model=TmbOutput)
def tmb(data: TmbInput) -> TmbOutput:
    return TmbOutput(tmb=round(calcular_tmb(data.peso, data.altura, data.edad, data.sexo), 1))


@router.post("/get", response_model=GetOutput)
def get_endpoint(data: GetInput) -> GetOutput:
    return GetOutput(get=round(calcular_get(data.tmb, data.actividad), 1))


@router.post("/imc", response_model=ImcOutput)
def imc(data: ImcInput) -> ImcOutput:
    valor = calcular_imc(data.peso, data.altura)
    return ImcOutput(imc=round(valor, 2), categoria=categoria_imc(valor))


@router.post("/calorias", response_model=CaloriasOutput)
def calorias(data: CaloriasInput) -> CaloriasOutput:
    kcal = calorias_recomendadas(
        data.objetivo, data.nivel, data.agresividad, data.get, enfoque_recomp=data.enfoque_recomp
    )
    if data.tmb is not None and data.sexo is not None:
        kcal = limitar_deficit(kcal, data.get, data.tmb, data.sexo)
    return CaloriasOutput(
        calorias_recomendadas=round(kcal, 0),
        ajuste_calorico=round(abs(kcal - data.get), 0),
        tipo_ajuste=tipo_ajuste(kcal, data.get),
    )


@router.post("/macros", response_model=Macros)
def macros(data: MacrosInput) -> Macros:
    peso = peso_referencia(data.peso, data.altura) if data.altura else data.peso
    return calcular_macros(peso, data.calorias, data.objetivo, data.sexo)


@router.post("/proyeccion", response_model=ProyeccionOutput | None)
def proyeccion(data: ProyeccionInput) -> ProyeccionOutput | None:
    """Duración, peso y composición al final de la etapa. Devuelve null si no
    hay cambio de peso que planificar."""
    p = proyectar(
        data.objetivo,
        data.sexo,
        data.peso,
        data.grasa,
        data.ajuste_kcal,
        data.ganancia_semanal,
        data.semanas,
    )
    if p is None:
        return None
    return ProyeccionOutput(
        semanas=round(p.semanas, 1),
        peso_final=round(p.peso_final, 2),
        musculo_kg=round(p.musculo, 2),
        grasa_kg=round(p.grasa, 2),
        grasa_pct=round(p.grasa_pct, 1),
    )


@router.get("/duracion-minima")
def duracion_minima_endpoint(
    objetivo: Objetivo, nivel: Nivel, grasa: float, sexo: Sexo
) -> dict[str, int]:
    return {"semanas_minimas": duracion_minima(objetivo, nivel, grasa, sexo)}


@router.get("/ganancia-muscular-semanal")
def ganancia_endpoint(
    objetivo: Objetivo,
    nivel: Nivel,
    agresividad: Agresividad,
    actividad: float,
    sexo: Sexo,
    edad: int,
) -> dict[str, float]:
    return {
        "kg_por_semana": round(
            ganancia_muscular_semanal(objetivo, nivel, agresividad, actividad, sexo, edad), 4
        )
    }


@router.get("/avisos")
def avisos_endpoint(objetivo: Objetivo, sexo: Sexo, grasa: float) -> dict[str, list[Aviso]]:
    return {"avisos": fn_avisos(objetivo, sexo, grasa)}
