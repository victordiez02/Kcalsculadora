"""Constantes y parámetros de las fórmulas.

Toda la configuración numérica (multiplicadores, factores, umbrales)
vive aquí para que tocar la ciencia no implique tocar la lógica.
"""

from __future__ import annotations

from typing import Final

# --- Mifflin-St Jeor (TMB) ---
TMB_PESO: Final = 10.0
TMB_ALTURA: Final = 6.25
TMB_EDAD: Final = 5.0
TMB_OFFSET_HOMBRE: Final = 5.0
TMB_OFFSET_MUJER: Final = -161.0

# --- Estimación de % grasa (Deurenberg) ---
GRASA_IMC_COEF: Final = 1.20
GRASA_EDAD_COEF: Final = 0.23
GRASA_SEXO_COEF: Final = 10.8
GRASA_CONST: Final = 5.4
# Edad efectiva máxima para evitar que el término de edad crezca sin límite
GRASA_AJUSTE_EDAD_LIMITE: Final = 36
# Ajuste negativo (pp) según nivel de entrenamiento (personas entrenadas tienen menos grasa real)
GRASA_AJUSTE_NIVEL: Final = {
    "principiante": 0.0,
    "intermedio": 2.5,
    "avanzado": 5.0,
}

# --- Niveles de actividad (Mifflin-St Jeor) ---
ACTIVIDAD_MIFFLIN: Final = {
    "sedentario": 1.2,
    "ligera": 1.375,
    "moderada": 1.55,
    "alta": 1.725,
    "muy_alta": 1.9,
}

# --- Niveles de actividad (Eric Helms, avanzados) ---
ACTIVIDAD_HELMS: Final = {
    "sedentario": 1.35,
    "ligera": 1.55,
    "activa": 1.75,
    "muy_activa": 1.95,
}

# --- Agresividad: posición dentro del rango de déficit o superávit (0 a 1) ---
AGRESIVIDAD: Final = {
    "muy_baja": 0.0,
    "baja": 0.25,
    "moderada": 0.5,
    "alta": 0.75,
    "muy_alta": 1.0,
}

# --- Déficit / superávit como fracción del GET (min, max) ---
# Déficit: equivale a perder hasta un ~1 % del peso por semana (Helms et al. 2014).
DEFICIT_PCT_GET: Final = (0.10, 0.25)
# Superávit: 10-20 % y más prudente cuanto más avanzado (Iraki et al. 2019).
SUPERAVIT_PCT_GET: Final = {
    "principiante": (0.10, 0.20),
    "intermedio": (0.05, 0.15),
    "avanzado": (0.05, 0.10),
}

# --- Límites de seguridad del déficit ---
# Nunca se baja de este mínimo de kcal (AHA/ACC/TOS 2013).
KCAL_MINIMAS: Final = {"M": 1500, "F": 1200}
EDAD_MIN_DEFICIT: Final = 18
IMC_MIN_DEFICIT: Final = 18.5

# --- Macronutrientes (g/kg) ---
# - Volumen: 1.6-2.2 g/kg de proteína (Iraki et al. 2019).
# - Definición: 2.3-3.1 g/kg de masa magra (Helms et al. 2014), que equivale a
#   unos 2 g/kg de peso total.
# - Mujer: mínimo de ~1.0 g/kg de grasa para no comprometer eje hormonal.
PROTEINA_DEF_G_KG: Final = {"M": 2.0, "F": 2.0}
PROTEINA_VOL_G_KG: Final = {"M": 1.6, "F": 1.6}
PROTEINA_MANT_G_KG: Final = {"M": 1.6, "F": 1.8}

GRASA_DEF_G_KG: Final = {"M": 0.8, "F": 1.0}
GRASA_VOL_G_KG: Final = {"M": 1.0, "F": 1.0}
GRASA_MANT_G_KG: Final = {"M": 0.9, "F": 1.0}

# Con sobrepeso, los g/kg se aplican sobre el peso ajustado:
# peso ideal + 0.25 * (peso - peso ideal), con el peso ideal en IMC 25.
IMC_PESO_IDEAL: Final = 25
FACTOR_PESO_AJUSTADO: Final = 0.25

# --- Recomposición corporal (objetivo "mant") ---
# Sesgo calórico por enfoque elegido por el usuario.
RECOMP_AJUSTE_PCT_GET: Final = {
    "musculo": 0.05,  # superávit suave
    "equilibrio": 0.0,  # balance neutro
    "grasa": -0.10,  # déficit suave
}
RECOMP_AJUSTE_MAX_KCAL: Final = 250
# Multiplicador sobre la ganancia muscular semanal según enfoque.
RECOMP_GANANCIA_FACTOR: Final = {
    "musculo": 1.2,
    "equilibrio": 1.0,
    "grasa": 0.75,
}
# Duración mínima recomendada para una recomposición.
DURACION_MIN_RECOMP: Final = 12

KCAL_POR_G_PROTEINA: Final = 4
KCAL_POR_G_GRASA: Final = 9
KCAL_POR_G_CARBO: Final = 4

# --- Cálculo de semanas ---
KCAL_POR_KG_GRASA: Final = 7700
SEMANAS_POR_MES: Final = 4.35

# --- Ganancia muscular base (kg/mes) ---
GANANCIA_MENSUAL_VOL: Final = {
    "principiante": 1.0,
    "intermedio": 0.6,
    "avanzado": 0.3,
}

GANANCIA_MENSUAL_DEF: Final = {
    "principiante": 0.35,
    "intermedio": 0.15,
    "avanzado": 0.05,
}

# Ajuste por agresividad sobre la ganancia muscular
AJUSTE_GANANCIA_VOL_AGRESIVIDAD: Final = {
    "muy_baja": 0.8,
    "baja": 0.9,
    "moderada": 1.0,
    "alta": 1.1,
    "muy_alta": 1.2,
}

AJUSTE_GANANCIA_DEF_AGRESIVIDAD: Final = {
    "muy_baja": 1.0,
    "baja": 0.9,
    "moderada": 0.8,
    "alta": 0.6,
    "muy_alta": 0.4,
}


# Ajuste por nivel de actividad (umbrales sobre el multiplicador de actividad)
def ajuste_actividad_vol(actividad: float) -> float:
    if actividad <= 1.35:
        return 0.85
    if actividad <= 1.55:
        return 1.0
    if actividad <= 1.75:
        return 1.1
    return 1.15


def ajuste_actividad_def(actividad: float) -> float:
    if actividad <= 1.35:
        return 0.9
    if actividad <= 1.55:
        return 1.0
    if actividad <= 1.75:
        return 1.05
    return 1.1


# Factor sexo sobre la ganancia muscular (mujer ~80% del hombre)
FACTOR_GANANCIA_SEXO_HOMBRE: Final = 1.0
FACTOR_GANANCIA_SEXO_MUJER: Final = 0.8

# --- Duración mínima recomendada (semanas) ---
DURACION_MIN_DEF: Final = {"principiante": 10, "intermedio": 9, "avanzado": 8}
# Tope de una etapa de definición: 16 semanas o un 10 % del peso (NHLBI)
DURACION_MAX_DEF: Final = 16
PERDIDA_MAX_ETAPA: Final = 0.10
# Duración recomendada de un volumen
DURACION_MIN_VOL: Final = {"principiante": 16, "intermedio": 14, "avanzado": 12}

# Extensión adicional de volumen si grasa es baja
EXTENSION_VOL_GRASA_BAJA_SEMANAS: Final = 2

# --- Umbrales de % grasa por sexo ---
# Meta de una definición: rango atlético (ACE: 6-13 % hombres, 14-20 % mujeres)
GRASA_META_DEF: Final = {"M": 12, "F": 20}
# Mínimo de ese rango. Es la meta si el % es estimado y ya está bajo la normal
GRASA_MIN_DEF: Final = {"M": 6, "F": 14}
# Por encima no se recomienda superávit
GRASA_MAX_VOL: Final = {"M": 19, "F": 25}
GRASA_BAJA_VOL: Final = {"M": 12, "F": 20}
GRASA_RECOMENDAR_DEF: Final = {"M": 16.5, "F": 23.5}
GRASA_RECOMENDAR_VOL: Final = {"M": 12, "F": 20}

# --- Categorías de IMC ---
IMC_CATEGORIAS: Final = [
    (18.5, "Bajo peso"),
    (25.0, "Peso normal"),
    (30.0, "Sobrepeso"),
    (35.0, "Obesidad I"),
    (40.0, "Obesidad II"),
    (float("inf"), "Obesidad III"),
]

# --- Validaciones de entrada ---
LIMITES = {
    "peso": (30, 200),
    "altura": (100, 250),
    "edad": (14, 100),
    "grasa": (5, 50),
    "actividad": (1.2, 1.95),
}


# Factor edad sobre ganancia muscular (función a trozos)
def multiplicador_ganancia_edad(edad: int) -> float:
    if edad < 18:
        return 0.8
    if edad <= 30:
        return 1.0
    if edad <= 40:
        return 1.0 - (edad - 30) * 0.01
    if edad <= 50:
        return 0.9 - (edad - 40) * 0.02
    if edad <= 60:
        return 0.7 - (edad - 50) * 0.02
    return max(0.5 - (edad - 60) * 0.01, 0.3)
