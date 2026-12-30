"""Avisos contextuales según composición corporal y objetivo."""

from __future__ import annotations

from .. import constants
from ..schemas import Aviso, EnfoqueRecomp, Objetivo, Sexo

AVISO_ESTIMACION = " Es una estimación y puede fallar varios puntos: si puedes, mídelo e indícalo."


def _con_deficit(objetivo: Objetivo, enfoque: EnfoqueRecomp) -> bool:
    return objetivo == "def" or (objetivo == "mant" and enfoque == "grasa")


def motivo_mantener(
    objetivo: Objetivo,
    sexo: Sexo,
    grasa_pct: float,
    edad: int | None = None,
    imc: float | None = None,
    enfoque: EnfoqueRecomp = "equilibrio",
    grasa_estimada: bool = False,
) -> str | None:
    """Motivo por el que no conviene el déficit o superávit pedido, si lo hay.
    En ese caso el plan se queda en calorías de mantenimiento.

    Un % de grasa estimado puede fallar varios puntos: por sí solo no impide un
    volumen, y una definición solo si es extremadamente bajo."""
    if objetivo == "vol" and not grasa_estimada and grasa_pct > constants.GRASA_MAX_VOL[sexo]:
        return (
            "Tu % de grasa es alto para un volumen: te mostramos calorías de mantenimiento. "
            "Considera una fase de definición primero."
        )

    if not _con_deficit(objetivo, enfoque):
        return None
    if edad is not None and edad < constants.EDAD_MIN_DEFICIT:
        return (
            "No recomendamos un déficit a menores de 18 años: te mostramos calorías de "
            "mantenimiento. Si quieres perder peso, consulta con un profesional sanitario."
        )
    if imc is not None and imc < constants.IMC_MIN_DEFICIT:
        return (
            "Tu IMC indica bajo peso: no conviene un déficit, así que te mostramos calorías "
            "de mantenimiento. Consulta con un profesional sanitario."
        )
    limite = constants.GRASA_MIN_DEF if grasa_estimada else constants.GRASA_META_DEF
    if grasa_pct <= limite[sexo]:
        return (
            "Tu % de grasa ya es bajo para seguir perdiendo: te mostramos calorías de "
            "mantenimiento. Plantea un volumen controlado."
        )
    return None


def avisos(
    objetivo: Objetivo,
    sexo: Sexo,
    grasa_pct: float,
    edad: int | None = None,
    imc: float | None = None,
    enfoque: EnfoqueRecomp = "equilibrio",
    grasa_estimada: bool = False,
) -> list[Aviso]:
    motivo = motivo_mantener(objetivo, sexo, grasa_pct, edad, imc, enfoque, grasa_estimada)
    if motivo:
        return [Aviso(nivel="danger", mensaje=motivo)]

    out: list[Aviso] = []
    if objetivo == "mant":
        out.append(
            Aviso(
                nivel="info",
                mensaje=(
                    "Recomposición: progresa despacio. Con "
                    f"~{constants.PROTEINA_MANT_G_KG[sexo]} g/kg de proteína al día "
                    "ya cubres la síntesis muscular; prioriza los carbohidratos para "
                    "tener energía y rendir en cada entreno."
                ),
            )
        )

    if grasa_pct >= constants.GRASA_RECOMENDAR_DEF[sexo]:
        out.append(
            Aviso(
                nivel="warning" if objetivo == "vol" else "info",
                mensaje=(
                    "Tu % de grasa sugiere una fase de definición antes de plantear un volumen."
                    + (AVISO_ESTIMACION if grasa_estimada and objetivo == "vol" else "")
                ),
            )
        )
    elif grasa_pct <= constants.GRASA_META_DEF[sexo] and _con_deficit(objetivo, enfoque):
        # Solo se llega aquí con un % estimado: con uno real no habría déficit.
        out.append(
            Aviso(
                nivel="warning",
                mensaje="Tu % de grasa ya parece bajo para seguir perdiendo." + AVISO_ESTIMACION,
            )
        )
    elif grasa_pct <= constants.GRASA_RECOMENDAR_VOL[sexo]:
        out.append(
            Aviso(
                nivel="info",
                mensaje=("Tu % de grasa es bajo: una fase de volumen sería buena candidata."),
            )
        )

    return out
