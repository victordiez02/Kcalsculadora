import type { CalculoInput, CalculoOutput } from "@/types";

export const entrada: CalculoInput = {
  peso: 70,
  altura: 170,
  edad: 25,
  sexo: "M",
  grasa: null,
  nivel: "principiante",
  actividad: 1.55,
  objetivo: "def",
  agresividad: "moderada",
  enfoque_recomp: "equilibrio",
};

/** Respuesta de /plan para un plan de definición. */
export function crearResultado(cambios: Partial<CalculoOutput> = {}): CalculoOutput {
  return {
    imc: 24.22,
    imc_categoria: "Peso normal",
    tmb: 1642.5,
    get: 2545.9,
    masa_magra: 52.5,
    grasa_estimada: 25,
    grasa_es_estimada: false,
    peso_objetivo: 59.11,
    calorias_recomendadas: 2179,
    macros: { proteinas: 112, grasas: 56, carbohidratos: 306.8 },
    semanas_necesarias: 20.7,
    semanas_minimas: 10,
    ajuste_calorico: 367,
    tipo_ajuste: "reducir",
    ganancia_muscular_kg: 1.67,
    perdida_grasa_kg: 10.89,
    grasa_objetivo: 10,
    avisos: [],
    ajuste_recomendado: null,
    factor_actividad: 1.55,
    detalle: {
      tmb_coef_peso: 10,
      tmb_coef_altura: 6.25,
      tmb_coef_edad: 5,
      tmb_offset: 5,
      grasa_coef_imc: 1.2,
      grasa_coef_edad: 0.23,
      grasa_coef_sexo: 10.8,
      grasa_const: 5.4,
      grasa_sexo_val: 1,
      grasa_edad_efectiva: 25,
      grasa_ajuste_nivel: 0,
      proteina_g_kg: 1.6,
      grasa_g_kg: 0.8,
      kcal_por_g_proteina: 4,
      kcal_por_g_grasa: 9,
      kcal_por_g_carbo: 4,
      agresividad_valor: 0.6,
      deficit_rango: [250, 500],
      superavit_rango: null,
      superavit_factor: null,
      recomp_pct_get: null,
      recomp_ajuste_max: null,
      recomp_ganancia_factor: null,
      recomp_perdida_grasa_factor: null,
      ganancia_base_mensual: 0.35,
      ganancia_aj_agresividad: 0.8,
      ganancia_aj_actividad: 1,
      ganancia_factor_sexo: 1,
      ganancia_factor_edad: 1,
      ganancia_semanal_kg: 0.07,
      kcal_por_kg_grasa: 7700,
      suavizado_semanas: 1.5,
      ajuste_duracion: 0.95,
    },
    ...cambios,
  };
}

export function respuestaJson(cuerpo: unknown, status = 200): Response {
  return new Response(JSON.stringify(cuerpo), {
    status,
    headers: { "Content-Type": "application/json" },
  });
}
