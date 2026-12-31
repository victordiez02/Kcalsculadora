import { crearSemana, type Objetivos, type Preferencias, type Semana } from "@/lib/dieta";

/** Pasos del generador, en el orden en que ocurren. */
export const PASOS = [
  "Repartimos tus calorías entre las comidas",
  "Buscamos platos que encajen contigo",
  "Pesamos cada ingrediente",
  "Comprobamos que cuadran los macros",
] as const;

const PAUSA_MS = import.meta.env.MODE === "test" ? 0 : 1100;

interface Entrada {
  objetivos: Objetivos;
  preferencias: Preferencias;
  vuelta?: number;
}

/**
 * MOCK: simula la API de dietas con platos de ejemplo, sin IA ni red.
 * Para conectarla de verdad basta con cambiar el cuerpo de esta función.
 */
export async function generarSemana(
  { objetivos, preferencias, vuelta }: Entrada,
  alAvanzar: (paso: number) => void,
): Promise<Semana> {
  // Si no hay platos posibles, falla antes de hacer esperar.
  const semana = crearSemana(objetivos, preferencias, vuelta);
  for (let paso = 0; paso < PASOS.length; paso++) {
    alAvanzar(paso);
    await new Promise((listo) => setTimeout(listo, PAUSA_MS));
  }
  return semana;
}
