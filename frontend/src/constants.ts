/**
 * Catálogos UI (etiquetas y opciones). Los valores numéricos los expone
 * el backend en /config, pero replicamos las opciones aquí para que el
 * formulario pueda renderizar sin red.
 */

export const SEXOS = [
  { id: "M", label: "Hombre" },
  { id: "F", label: "Mujer" },
] as const;

export const NIVELES = [
  { id: "principiante", label: "Principiante", hint: "menos de 1 año" },
  { id: "intermedio", label: "Intermedio", hint: "1 a 5 años" },
  { id: "avanzado", label: "Avanzado", hint: "más de 5 años" },
] as const;

export const OBJETIVOS = [
  { id: "def", label: "Definición", hint: "Perder grasa conservando el músculo" },
  {
    id: "mant",
    label: "Recomposición",
    hint: "Ganar músculo y perder grasa a la vez, más despacio",
  },
  { id: "vol", label: "Volumen", hint: "Ganar músculo aceptando algo de grasa" },
] as const;

export const ENFOQUES_RECOMP = [
  { id: "musculo", label: "Más músculo", hint: "superávit muy ligero" },
  { id: "equilibrio", label: "Equilibrado", hint: "balance neutro" },
  { id: "grasa", label: "Más definición", hint: "déficit muy ligero" },
] as const;

export const AGRESIVIDADES = [
  { id: "muy_baja", label: "muy baja" },
  { id: "baja", label: "baja" },
  { id: "moderada", label: "moderada" },
  { id: "alta", label: "alta" },
  { id: "muy_alta", label: "muy alta" },
] as const;

/** Déficit y superávit en % del GET (mínimo y máximo), como en el backend. */
export const DEFICIT_PCT = [10, 25] as const;
export const SUPERAVIT_PCT = {
  principiante: [10, 20],
  intermedio: [5, 15],
  avanzado: [5, 10],
} as const;

export const ACTIVIDADES_MIFFLIN = [
  { value: 1.2, label: "Sedentario", hint: "poco o nada de ejercicio" },
  { value: 1.375, label: "Ligera", hint: "1–3 días/semana" },
  { value: 1.55, label: "Moderada", hint: "3–5 días/semana" },
  { value: 1.725, label: "Alta", hint: "6–7 días/semana" },
  { value: 1.9, label: "Muy alta", hint: "entrenos dobles o trabajo físico" },
] as const;

export const ACTIVIDADES_HELMS = [
  {
    value: 1.35,
    label: "Sedentario + entreno",
    hint: "3–6 días entreno fuerza",
  },
  {
    value: 1.55,
    label: "Ligeramente activo + entreno",
    hint: "3–6 días entreno",
  },
  { value: 1.75, label: "Activo + entreno", hint: "3–6 días entreno" },
  { value: 1.95, label: "Muy activo + entreno", hint: "3–6 días entreno" },
] as const;

export const LIMITES = {
  peso: { min: 30, max: 200, step: 0.1 },
  altura: { min: 100, max: 250, step: 1 },
  edad: { min: 14, max: 100, step: 1 },
  grasa: { min: 5, max: 50, step: 0.1 },
} as const;

export const IMC_BANDAS = [
  { tope: 18.5, label: "Bajo peso", color: "#A9C3DA" },
  { tope: 25, label: "Normal", color: "#A9C99B" },
  { tope: 30, label: "Sobrepeso", color: "#E5C77B" },
  { tope: 35, label: "Obesidad I", color: "#DBA066" },
  { tope: 40, label: "Obesidad II", color: "#CC8258" },
  { tope: 45, label: "Obesidad III", color: "#B85542" },
] as const;

export const SUPERMERCADOS = [
  { id: "mercadona", label: "Mercadona" },
  { id: "carrefour", label: "Carrefour" },
  { id: "lidl", label: "Lidl" },
  { id: "dia", label: "Dia" },
] as const;

export const NUM_COMIDAS = [
  { id: "3", label: "3 comidas", hint: "desayuno, comida y cena" },
  { id: "4", label: "4 comidas", hint: "añade merienda" },
  { id: "5", label: "5 comidas", hint: "añade media mañana y merienda" },
] as const;

export const VARIEDADES = [
  { id: "baja", label: "Cocinar poco", hint: "2 menús que se alternan" },
  { id: "media", label: "Término medio", hint: "4 menús repartidos" },
  { id: "alta", label: "Cada día distinto", hint: "7 menús diferentes" },
] as const;

export const INTOLERANCIAS = [
  { id: "gluten", label: "Gluten" },
  { id: "lactosa", label: "Lácteos" },
  { id: "frutos_secos", label: "Frutos secos" },
  { id: "huevo", label: "Huevo" },
  { id: "pescado", label: "Pescado" },
  { id: "marisco", label: "Marisco" },
  { id: "soja", label: "Soja" },
  { id: "sesamo", label: "Sésamo" },
] as const;

export const SUGERENCIAS_EVITAR = ["atún", "brócoli", "espinacas", "legumbres", "tofu", "ternera"];
export const SUGERENCIAS_FAVORITOS = ["pollo", "salmón", "huevo", "arroz", "aguacate", "avena"];
