"""Avisos contextuales según composición corporal y objetivo."""

from __future__ import annotations

from .. import constants
from ..schemas import Aviso, EnfoqueRecomp, Objetivo, Sexo


def motivo_mantener(
    objetivo: Objetivo,
    sexo: Sexo,
    grasa_pct: float,
    edad: int | None = None,
    imc: float | None = None,
    enfoque: EnfoqueRecomp = "equilibrio",
) -> str | None:
    """Motivo por el que no conviene el déficit o superávit pedido, si lo hay.
    En ese caso el plan se queda en calorías de mantenimiento."""
    if objetivo == "vol" and grasa_pct > constants.GRASA_MAX_VOL[sexo]:
        return (
            "Tu % de grasa es alto para un volumen: te mostramos calorías de mantenimiento. "
            "Considera una fase de definición primero."
        )

    con_deficit = objetivo == "def" or (objetivo == "mant" and enfoque == "grasa")
    if not con_deficit:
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
    if grasa_pct <= constants.GRASA_META_DEF[sexo]:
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
) -> list[Aviso]:
    motivo = motivo_mantener(objetivo, sexo, grasa_pct, edad, imc, enfoque)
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
                ),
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
