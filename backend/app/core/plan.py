"""Orquestador: combina todos los cálculos en un plan completo."""

from __future__ import annotations

from .. import constants
from ..schemas import (
    CalculoInput,
    CalculoOutput,
    Detalle,
    Nivel,
    Objetivo,
    Sexo,
)
from .avisos import avisos
from .calorias import calorias_recomendadas, tipo_ajuste
from .ganancia import duracion_minima, ganancia_muscular_semanal
from .get import calcular_get
from .grasa import estimar_grasa, grasa_deurenberg, masa_magra
from .imc import calcular_imc, categoria_imc
from .macros import calcular_macros, macros_g_kg, peso_referencia
from .peso_objetivo import calcular_peso_objetivo
from .semanas import ajuste_recomendado, calcular_semanas
from .tmb import calcular_tmb


def _ganancia_total_periodo(ganancia_sem: float, semanas: float | None, semanas_min: int) -> float:
    """Pondera la ganancia muscular del periodo:
    +30 % por semana sobre el mínimo, o reducción proporcional (hasta 50 %)
    si el plan dura menos."""
    # 0 semanas es un valor válido (no hay cambio de peso previsto).
    semanas_eff = semanas if semanas is not None else semanas_min
    diff = semanas_eff - semanas_min
    if diff > 0:
        return ganancia_sem * (semanas_eff + diff * 0.3)
    return ganancia_sem * semanas_eff * max(0.0, 1 + diff / semanas_min * 0.5)


def _params_ganancia(
    objetivo: Objetivo, nivel: Nivel, actividad: float, agr_val: float
) -> tuple[float, float, float]:
    """(ganancia_base_mensual, aj_agresividad, aj_actividad)."""
    if objetivo == "vol":
        return (
            constants.GANANCIA_MENSUAL_VOL[nivel],
            constants.AJUSTE_GANANCIA_VOL_AGRESIVIDAD[agr_val],
            constants.ajuste_actividad_vol(actividad),
        )
    if objetivo == "def":
        return (
            constants.GANANCIA_MENSUAL_DEF[nivel],
            constants.AJUSTE_GANANCIA_DEF_AGRESIVIDAD[agr_val],
            constants.ajuste_actividad_def(actividad),
        )
    # mant: curva de definición sin penalización por agresividad
    return (
        constants.GANANCIA_MENSUAL_DEF[nivel],
        1.0,
        constants.ajuste_actividad_def(actividad),
    )


def _perdida_grasa(
    objetivo: Objetivo,
    sexo: Sexo,
    peso: float,
    peso_obj: float,
    grasa_pct: float,
    enfoque: str,
) -> float:
    if objetivo == "def":
        return max(0.0, peso - peso_obj)
    if objetivo == "mant":
        delta = grasa_pct - constants.GRASA_OBJ_MANT[sexo]
        return max(0.0, delta / 100 * peso * constants.RECOMP_PERDIDA_GRASA_FACTOR[enfoque])
    return 0.0


def construir_plan(data: CalculoInput) -> CalculoOutput:
    grasa_es_estimada = data.grasa is None
    grasa = (
        estimar_grasa(data.peso, data.altura, data.edad, data.sexo, data.nivel)
        if data.grasa is None
        else data.grasa
    )
    enfoque = data.enfoque_recomp or "equilibrio"

    mm = masa_magra(data.peso, grasa)
    tmb = calcular_tmb(data.peso, data.altura, data.edad, data.sexo)
    get_kcal = calcular_get(tmb, data.actividad)
    imc = calcular_imc(data.peso, data.altura)

    ganancia_sem = ganancia_muscular_semanal(
        data.objetivo, data.nivel, data.agresividad, data.actividad, data.sexo, data.edad
    )
    if data.objetivo == "mant":
        ganancia_sem *= constants.RECOMP_GANANCIA_FACTOR[enfoque]

    semanas_min = duracion_minima(data.objetivo, data.nivel, grasa, data.sexo)
    ganancia_proyectada = ganancia_sem * semanas_min
    peso_obj = calcular_peso_objetivo(
        data.peso, mm, ganancia_proyectada, data.objetivo, data.sexo, grasa
    )
    calorias = calorias_recomendadas(
        data.objetivo, data.nivel, data.agresividad, get_kcal, enfoque_recomp=data.enfoque_recomp
    )
    peso_macros = peso_referencia(data.peso, data.altura)
    macros = calcular_macros(peso_macros, calorias, data.objetivo, data.sexo)

    semanas = calcular_semanas(
        data.objetivo, data.agresividad, data.peso, peso_obj, calorias, get_kcal
    )
    if data.objetivo == "mant":
        # En recomposición el balance calórico es ~0: la duración se fija
        # por la mínima recomendada (proceso lento por naturaleza).
        semanas = float(semanas_min)

    ajuste = ajuste_recomendado(
        data.objetivo,
        data.agresividad,
        semanas,
        semanas_min,
        calorias,
        get_kcal,
        data.peso,
        peso_obj,
        data.sexo,
        peso_macros,
    )
    ganancia_total = _ganancia_total_periodo(ganancia_sem, semanas, semanas_min)
    perdida_grasa_kg = _perdida_grasa(data.objetivo, data.sexo, data.peso, peso_obj, grasa, enfoque)
    grasa_obj = constants.GRASA_OBJ_POR_OBJETIVO[data.objetivo][data.sexo]

    detalle = _construir_detalle(
        data,
        ganancia_sem,
        enfoque,
        ganancia_proyectada=ganancia_proyectada,
        peso_sin_cambio=peso_obj == data.peso,
    )

    return CalculoOutput(
        imc=round(imc, 2),
        imc_categoria=categoria_imc(imc),
        tmb=round(tmb, 1),
        get=round(get_kcal, 1),
        masa_magra=round(mm, 2),
        grasa_estimada=round(grasa, 1),
        grasa_es_estimada=grasa_es_estimada,
        peso_objetivo=round(peso_obj, 2),
        calorias_recomendadas=round(calorias, 0),
        macros=macros,
        semanas_necesarias=round(semanas, 1) if semanas is not None else None,
        semanas_minimas=semanas_min,
        ajuste_calorico=round(abs(calorias - get_kcal), 0),
        tipo_ajuste=tipo_ajuste(calorias, get_kcal),
        ganancia_muscular_kg=round(max(0.0, ganancia_total), 2),
        perdida_grasa_kg=round(perdida_grasa_kg, 2),
        grasa_objetivo=grasa_obj,
        avisos=avisos(data.objetivo, data.sexo, grasa),
        ajuste_recomendado=ajuste,
        factor_actividad=data.actividad,
        detalle=detalle,
    )


def _construir_detalle(
    data: CalculoInput,
    ganancia_sem: float,
    enfoque: str,
    *,
    ganancia_proyectada: float,
    peso_sin_cambio: bool,
) -> Detalle:
    """Valores intermedios para la explicación paso a paso del frontend."""
    agr_val = constants.AGRESIVIDAD[data.agresividad]
    proteina_g_kg, grasa_g_kg = macros_g_kg(data.objetivo, data.sexo)
    base_mensual, aj_agr, aj_act = _params_ganancia(
        data.objetivo, data.nivel, data.actividad, agr_val
    )

    deficit_rango: list[float] | None = None
    superavit_rango: list[float] | None = None
    superavit_factor: float | None = None
    recomp_pct_get: float | None = None
    recomp_ganancia_factor: float | None = None
    recomp_perdida_grasa_factor: float | None = None
    ajuste_dur: float | None = None

    if data.objetivo == "def":
        deficit_rango = list(constants.DEFICIT_POR_NIVEL[data.nivel])
        ajuste_dur = constants.AJUSTE_DURACION_DEF[agr_val]
    elif data.objetivo == "vol":
        superavit_rango = list(constants.SUPERAVIT_POR_NIVEL[data.nivel])
        superavit_factor = constants.AJUSTE_AGRESIVIDAD_VOL_SUPERAVIT[agr_val]
        ajuste_dur = constants.AJUSTE_DURACION_VOL[agr_val]
    else:
        recomp_pct_get = constants.RECOMP_AJUSTE_PCT_GET[enfoque]
        recomp_ganancia_factor = constants.RECOMP_GANANCIA_FACTOR[enfoque]
        recomp_perdida_grasa_factor = constants.RECOMP_PERDIDA_GRASA_FACTOR[enfoque]

    return Detalle(
        tmb_coef_peso=constants.TMB_PESO,
        tmb_coef_altura=constants.TMB_ALTURA,
        tmb_coef_edad=constants.TMB_EDAD,
        tmb_offset=constants.TMB_OFFSET_HOMBRE if data.sexo == "M" else constants.TMB_OFFSET_MUJER,
        grasa_coef_imc=constants.GRASA_IMC_COEF,
        grasa_coef_edad=constants.GRASA_EDAD_COEF,
        grasa_coef_sexo=constants.GRASA_SEXO_COEF,
        grasa_const=constants.GRASA_CONST,
        grasa_sexo_val=1 if data.sexo == "M" else 0,
        grasa_edad_efectiva=min(data.edad, constants.GRASA_AJUSTE_EDAD_LIMITE),
        grasa_ajuste_nivel=constants.GRASA_AJUSTE_NIVEL[data.nivel],
        grasa_sin_acotar=grasa_deurenberg(data.peso, data.altura, data.edad, data.sexo, data.nivel),
        peso_referencia=round(peso_referencia(data.peso, data.altura), 1),
        proteina_g_kg=proteina_g_kg,
        grasa_g_kg=grasa_g_kg,
        kcal_por_g_proteina=constants.KCAL_POR_G_PROTEINA,
        kcal_por_g_grasa=constants.KCAL_POR_G_GRASA,
        kcal_por_g_carbo=constants.KCAL_POR_G_CARBO,
        agresividad_valor=None if data.objetivo == "mant" else agr_val,
        deficit_rango=deficit_rango,
        superavit_rango=superavit_rango,
        superavit_factor=superavit_factor,
        recomp_pct_get=recomp_pct_get,
        recomp_ajuste_max=constants.RECOMP_AJUSTE_MAX_KCAL if data.objetivo == "mant" else None,
        recomp_ganancia_factor=recomp_ganancia_factor,
        recomp_perdida_grasa_factor=recomp_perdida_grasa_factor,
        ganancia_base_mensual=base_mensual,
        ganancia_aj_agresividad=aj_agr,
        ganancia_aj_actividad=aj_act,
        ganancia_factor_sexo=(
            constants.FACTOR_GANANCIA_SEXO_HOMBRE
            if data.sexo == "M"
            else constants.FACTOR_GANANCIA_SEXO_MUJER
        ),
        ganancia_factor_edad=constants.multiplicador_ganancia_edad(data.edad),
        ganancia_semanal_kg=round(ganancia_sem, 4),
        ganancia_proyectada_kg=round(ganancia_proyectada, 2),
        peso_objetivo_sin_cambio=peso_sin_cambio,
        kcal_por_kg_grasa=constants.KCAL_POR_KG_GRASA,
        suavizado_semanas=constants.SUAVIZADO_SEMANAS,
        ajuste_duracion=ajuste_dur,
    )
