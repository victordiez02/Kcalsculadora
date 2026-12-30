"""Orquestador: combina todos los cálculos en un plan completo."""

from __future__ import annotations

from .. import constants
from ..schemas import Agresividad, Aviso, CalculoInput, CalculoOutput, Detalle, Nivel, Objetivo
from .avisos import avisos, motivo_mantener
from .calorias import calorias_recomendadas, limitar_deficit, tipo_ajuste
from .ganancia import duracion_minima, ganancia_muscular_semanal
from .get import calcular_get
from .grasa import estimar_grasa, grasa_deurenberg, masa_magra
from .imc import calcular_imc, categoria_imc
from .macros import calcular_macros, macros_g_kg, peso_referencia
from .proyeccion import Proyeccion, ajuste_recomendado, kg_hasta_meta, limites_definicion, proyectar
from .tmb import calcular_tmb


def _params_ganancia(
    objetivo: Objetivo, nivel: Nivel, actividad: float, agresividad: Agresividad
) -> tuple[float, float, float]:
    """(ganancia_base_mensual, aj_agresividad, aj_actividad)."""
    if objetivo == "vol":
        return (
            constants.GANANCIA_MENSUAL_VOL[nivel],
            constants.AJUSTE_GANANCIA_VOL_AGRESIVIDAD[agresividad],
            constants.ajuste_actividad_vol(actividad),
        )
    if objetivo == "def":
        return (
            constants.GANANCIA_MENSUAL_DEF[nivel],
            constants.AJUSTE_GANANCIA_DEF_AGRESIVIDAD[agresividad],
            constants.ajuste_actividad_def(actividad),
        )
    # mant: curva de definición sin penalización por agresividad
    return (
        constants.GANANCIA_MENSUAL_DEF[nivel],
        1.0,
        constants.ajuste_actividad_def(actividad),
    )


def construir_plan(data: CalculoInput) -> CalculoOutput:
    grasa_es_estimada = data.grasa is None
    grasa = (
        estimar_grasa(data.peso, data.altura, data.edad, data.sexo, data.nivel)
        if data.grasa is None
        else data.grasa
    )
    enfoque = data.enfoque_recomp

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
    kcal_pedidas = calorias_recomendadas(
        data.objetivo, data.nivel, data.agresividad, get_kcal, enfoque_recomp=data.enfoque_recomp
    )
    calorias = limitar_deficit(kcal_pedidas, get_kcal, data.sexo)
    limitado = calorias > kcal_pedidas
    mantener = motivo_mantener(
        data.objetivo, data.sexo, grasa, data.edad, imc, enfoque, grasa_es_estimada
    )
    if mantener:
        calorias = get_kcal
    peso_macros = peso_referencia(data.peso, data.altura)
    macros = calcular_macros(peso_macros, calorias, data.objetivo, data.sexo)

    ajuste_kcal = calorias - get_kcal
    proyeccion = proyectar(
        data.objetivo,
        data.sexo,
        data.peso,
        grasa,
        ajuste_kcal,
        ganancia_sem,
        semanas_min,
        peso_minimo=constants.IMC_MIN_DEFICIT * (data.altura / 100) ** 2,
        grasa_estimada=grasa_es_estimada,
    )
    lista_avisos = avisos(
        data.objetivo, data.sexo, grasa, data.edad, imc, enfoque, grasa_es_estimada
    )
    if limitado and not mantener:
        lista_avisos.append(
            Aviso(
                nivel="warning",
                mensaje=(
                    "Hemos recortado el déficit para no bajar de un mínimo seguro de "
                    f"{constants.KCAL_MINIMAS[data.sexo]} kcal. Si quieres ir más rápido, "
                    "aumenta tu actividad en lugar de comer menos."
                ),
            )
        )
    if proyeccion and proyeccion.parcial:
        lista_avisos.append(
            Aviso(
                nivel="info",
                mensaje=(
                    "Este plan es solo una primera etapa. Al terminarla, pasa unas semanas "
                    "comiendo tu GET y vuelve a calcular para seguir."
                ),
            )
        )

    return CalculoOutput(
        imc=round(imc, 2),
        imc_categoria=categoria_imc(imc),
        tmb=round(tmb, 1),
        get=round(get_kcal, 1),
        masa_magra=round(mm, 2),
        grasa_estimada=round(grasa, 1),
        grasa_es_estimada=grasa_es_estimada,
        peso_objetivo=round(proyeccion.peso_final if proyeccion else data.peso, 2),
        calorias_recomendadas=round(calorias, 0),
        macros=macros,
        semanas_necesarias=round(proyeccion.semanas, 1) if proyeccion else None,
        semanas_minimas=semanas_min,
        ajuste_calorico=round(abs(ajuste_kcal), 0),
        tipo_ajuste=tipo_ajuste(calorias, get_kcal),
        ganancia_muscular_kg=round(proyeccion.musculo if proyeccion else 0, 2),
        perdida_grasa_kg=round(max(0.0, -proyeccion.grasa) if proyeccion else 0, 2),
        ganancia_grasa_kg=round(max(0.0, proyeccion.grasa) if proyeccion else 0, 2),
        grasa_objetivo=round(proyeccion.grasa_pct if proyeccion else grasa, 1),
        avisos=lista_avisos,
        ajuste_recomendado=ajuste_recomendado(
            data.objetivo, data.sexo, proyeccion, semanas_min, get_kcal, ajuste_kcal, peso_macros
        ),
        factor_actividad=data.actividad,
        detalle=_construir_detalle(
            data, grasa, ganancia_sem, enfoque, proyeccion, limitado, bool(mantener)
        ),
    )


def _construir_detalle(
    data: CalculoInput,
    grasa: float,
    ganancia_sem: float,
    enfoque: str,
    proyeccion: Proyeccion | None,
    limitado: bool,
    mantener: bool,
) -> Detalle:
    """Valores intermedios para la explicación paso a paso del frontend."""
    proteina_g_kg, grasa_g_kg = macros_g_kg(data.objetivo, data.sexo)
    base_mensual, aj_agr, aj_act = _params_ganancia(
        data.objetivo, data.nivel, data.actividad, data.agresividad
    )

    ajuste_rango: list[float] | None = None
    meta, semanas_max = limites_definicion(
        data.sexo,
        grasa,
        data.grasa is None,
        duracion_minima(data.objetivo, data.nivel, grasa, data.sexo),
    )
    recomp_pct_get: float | None = None
    recomp_ganancia_factor: float | None = None

    if data.objetivo == "def":
        ajuste_rango = list(constants.DEFICIT_PCT_GET)
    elif data.objetivo == "vol":
        ajuste_rango = list(constants.SUPERAVIT_PCT_GET[data.nivel])
    else:
        recomp_pct_get = constants.RECOMP_AJUSTE_PCT_GET[enfoque]
        recomp_ganancia_factor = constants.RECOMP_GANANCIA_FACTOR[enfoque]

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
        agresividad_valor=None
        if data.objetivo == "mant"
        else constants.AGRESIVIDAD[data.agresividad],
        ajuste_rango=ajuste_rango,
        kcal_minimas=constants.KCAL_MINIMAS[data.sexo],
        deficit_limitado=limitado,
        en_mantenimiento=mantener,
        recomp_pct_get=recomp_pct_get,
        recomp_ajuste_max=constants.RECOMP_AJUSTE_MAX_KCAL if data.objetivo == "mant" else None,
        recomp_ganancia_factor=recomp_ganancia_factor,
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
        semanas_por_mes=constants.SEMANAS_POR_MES,
        kcal_por_kg_grasa=constants.KCAL_POR_KG_GRASA,
        cambio_semanal_kg=round(proyeccion.cambio_semanal, 3) if proyeccion else 0,
        grasa_meta=meta if data.objetivo == "def" else None,
        kg_hasta_meta=(
            round(kg_hasta_meta(data.peso, grasa, meta), 2) if data.objetivo == "def" else None
        ),
        perdida_max_etapa=constants.PERDIDA_MAX_ETAPA,
        semanas_max_def=semanas_max,
    )
