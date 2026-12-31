import { motion } from "motion/react";

import { decimal, entero } from "@/lib/formato";
import type { AjusteRecomendado, CalculoOutput } from "@/types";

/** Camino del peso actual al peso objetivo. */
export function ResumenPlan({ data, pesoActual }: { data: CalculoOutput; pesoActual: number }) {
  const { peso_objetivo: meta, semanas_necesarias: semanas } = data;
  const diferencia = Math.abs(pesoActual - meta);
  const conPlazo = semanas !== null;
  const ritmo = Math.abs(data.detalle.cambio_semanal_kg) * 1000;
  // Pendiente del dibujo: baja, sube o se queda plana.
  const [y1, y2] = diferencia < 0.3 ? [24, 24] : pesoActual > meta ? [8, 40] : [40, 8];

  return (
    <div className="flex flex-1 flex-col">
      <div className="flex flex-1 items-center gap-3 sm:gap-5">
        <Peso titulo="Hoy" kg={pesoActual} />
        <div className="relative h-14 flex-1" aria-hidden>
          <svg viewBox="0 0 100 48" preserveAspectRatio="none" className="h-full w-full">
            <path d={`M0 ${y1} C35 ${y1} 65 ${y2} 100 ${y2} V48 H0Z`} className="fill-ember/15" />
            <motion.path
              d={`M0 ${y1} C35 ${y1} 65 ${y2} 100 ${y2}`}
              fill="none"
              vectorEffect="non-scaling-stroke"
              className="stroke-ember"
              strokeWidth="3"
              initial={{ pathLength: 0 }}
              animate={{ pathLength: 1 }}
              transition={{ duration: 0.9, ease: "easeInOut", delay: 0.2 }}
            />
          </svg>
        </div>
        <Peso
          titulo={conPlazo ? `En ${decimal(semanas)} semanas` : "Sin etapa que planificar"}
          kg={meta}
        />
      </div>
      <dl className="mt-3 grid grid-cols-3 gap-3 border-t-2 border-ink/15 pt-3">
        <Dato nombre="Grasa">
          {data.perdida_grasa_kg > 0
            ? `−${decimal(data.perdida_grasa_kg)} kg`
            : data.ganancia_grasa_kg > 0
              ? `+${decimal(data.ganancia_grasa_kg)} kg`
              : "Sin cambios"}
          {conPlazo && (
            <Nota>
              Del {decimal(data.grasa_estimada)} al {decimal(data.grasa_objetivo)} %
            </Nota>
          )}
        </Dato>
        <Dato nombre="Músculo">
          {data.ganancia_muscular_kg > 0
            ? `+${decimal(data.ganancia_muscular_kg)} kg`
            : "Sin cambios"}
        </Dato>
        <Dato nombre="Ritmo">
          {ritmo > 0 ? (
            <span className="whitespace-nowrap">
              {entero(ritmo)} <span className="font-body text-xs font-normal">g/semana</span>
            </span>
          ) : (
            "Peso estable"
          )}
          {conPlazo && <Nota>Mínimo {data.semanas_minimas} semanas</Nota>}
        </Dato>
      </dl>
    </div>
  );
}

function Peso({ titulo, kg }: { titulo: string; kg: number }) {
  return (
    <div className="shrink-0">
      <p className="text-xs text-ink/75">{titulo}</p>
      <p className="font-display text-3xl font-semibold leading-none tabular-nums sm:text-4xl">
        {decimal(kg)}
        <span className="ml-1 font-mono text-xs font-normal text-ink/65">kg</span>
      </p>
    </div>
  );
}

export function Dato({ nombre, children }: { nombre: React.ReactNode; children: React.ReactNode }) {
  return (
    <div>
      <dt className="flex items-center gap-1.5 text-xs text-ink/75">{nombre}</dt>
      <dd className="mt-0.5 font-display text-lg font-semibold leading-tight tabular-nums">
        {children}
      </dd>
    </div>
  );
}

/** Aclaración pequeña bajo un dato. */
export function Nota({ children }: { children: React.ReactNode }) {
  return <span className="block font-body text-xs font-normal text-ink/75">{children}</span>;
}

export function Alternativa({ ajuste: a }: { ajuste: AjusteRecomendado }) {
  return (
    <section className="border-2 border-ochre bg-ochre/10 p-4">
      <h3 className="font-display text-lg font-semibold">Ajuste recomendado</h3>
      <p className="mt-1 text-sm leading-relaxed">{a.motivo}</p>
      <dl className="mt-3 grid grid-cols-2 gap-3 sm:grid-cols-4">
        <Dato nombre="Calorías">{entero(a.calorias)} kcal</Dato>
        <Dato nombre="Diferencia">±{entero(a.delta_kcal_dia)} kcal</Dato>
        <Dato nombre="Mínimo">{a.semanas_minimas} semanas</Dato>
        <Dato nombre="Ritmo">{a.gramos_por_semana} g/semana</Dato>
        <Dato nombre="Proteínas">{entero(a.macros.proteinas)} g</Dato>
        <Dato nombre="Grasas">{entero(a.macros.grasas)} g</Dato>
        <Dato nombre="Carbohidratos">{entero(a.macros.carbohidratos)} g</Dato>
      </dl>
    </section>
  );
}
