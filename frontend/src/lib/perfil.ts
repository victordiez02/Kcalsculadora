import { LIMITES } from "@/constants";
import type { Agresividad, CalculoInput, EnfoqueRecomp, Nivel, Objetivo, Sexo } from "@/types";

export interface Perfil {
  peso: number;
  altura: number;
  edad: number;
  sexo: Sexo;
  conoceGrasa: boolean;
  grasa: number;
  nivel: Nivel;
  actividad: number;
  objetivo: Objetivo;
  agresividad: Agresividad;
  enfoqueRecomp: EnfoqueRecomp;
}

export const PERFIL_INICIAL: Perfil = {
  peso: 70,
  altura: 170,
  edad: 25,
  sexo: "M",
  conoceGrasa: false,
  grasa: 15,
  nivel: "principiante",
  actividad: 1.55,
  objetivo: "mant",
  agresividad: "moderada",
  enfoqueRecomp: "equilibrio",
};

/** Devuelve el primer problema del formulario, o null si se puede enviar. */
export function validar(p: Perfil): string | null {
  const campos = [
    { nombre: "El peso", valor: p.peso, limites: LIMITES.peso, unidad: "kg" },
    { nombre: "La altura", valor: p.altura, limites: LIMITES.altura, unidad: "cm" },
    { nombre: "La edad", valor: p.edad, limites: LIMITES.edad, unidad: "años" },
    ...(p.conoceGrasa
      ? [{ nombre: "La grasa corporal", valor: p.grasa, limites: LIMITES.grasa, unidad: "%" }]
      : []),
  ];
  for (const { nombre, valor, limites, unidad } of campos) {
    // Un campo vacío es NaN, o null si se ha recuperado de localStorage.
    if (!Number.isFinite(valor) || valor < limites.min || valor > limites.max) {
      return `${nombre} debe estar entre ${limites.min} y ${limites.max} ${unidad}.`;
    }
  }
  return Number.isInteger(p.edad) ? null : "La edad debe ser un número entero.";
}

export function aEntrada(p: Perfil): CalculoInput {
  return {
    peso: p.peso,
    altura: p.altura,
    edad: p.edad,
    sexo: p.sexo,
    grasa: p.conoceGrasa ? p.grasa : null,
    nivel: p.nivel,
    actividad: p.actividad,
    objetivo: p.objetivo,
    agresividad: p.agresividad,
    enfoque_recomp: p.enfoqueRecomp,
  };
}
