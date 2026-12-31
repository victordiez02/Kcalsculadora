import ejemplo from "@/datos/semana-ejemplo.json";
import type { DietaInput, SemanaMenu } from "@/types";

/** Pasos del generador, en el orden en que ocurren. */
export const PASOS = [
  "Repartir las calorías del día",
  "Proponer platos a tu gusto",
  "Pesar cada ingrediente",
  "Comprobar que cuadran los macros",
] as const;

const PAUSA_MS = import.meta.env.MODE === "test" ? 0 : 1000;

/**
 * MOCK: devuelve siempre la misma semana, sin mirar la entrada.
 * Al conectar la IA solo cambia el cuerpo de esta función.
 */
export async function generarSemana(
  _entrada: DietaInput,
  alAvanzar: (paso: number) => void,
  senal: AbortSignal,
): Promise<SemanaMenu> {
  for (let paso = 0; paso < PASOS.length; paso++) {
    alAvanzar(paso);
    await new Promise((listo) => setTimeout(listo, PAUSA_MS));
    senal.throwIfAborted();
  }
  return ejemplo as SemanaMenu;
}
