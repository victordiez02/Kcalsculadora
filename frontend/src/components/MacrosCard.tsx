import { motion } from "motion/react";

import { entero } from "@/lib/formato";
import { cn } from "@/lib/utils";
import type { Macros } from "@/types";

const MACROS = [
  { id: "proteinas", nombre: "Proteínas", letra: "P", kcal: 4, tono: "bg-proteinas" },
  { id: "grasas", nombre: "Grasas", letra: "G", kcal: 9, tono: "bg-grasas" },
  { id: "carbohidratos", nombre: "Carbohidratos", letra: "C", kcal: 4, tono: "bg-carbohidratos" },
] as const;

/** Reparto de un día o de un plato: el ancho de cada tramo son sus calorías. */
export function BarraMacros({ macros, className }: { macros: Macros; className?: string }) {
  return (
    <div aria-hidden className={cn("flex h-3 overflow-hidden", className)}>
      {MACROS.map((m) => (
        <motion.div
          key={m.id}
          initial={{ flexGrow: 0.001 }}
          animate={{ flexGrow: Math.max(macros[m.id] * m.kcal, 0.001) }}
          transition={{ duration: 0.6, ease: [0.2, 0.7, 0.3, 1] }}
          className={cn("basis-0", m.tono)}
        />
      ))}
    </div>
  );
}

export function MacrosCard({ macros }: { macros: Macros }) {
  const total = Math.max(
    MACROS.reduce((s, m) => s + macros[m.id] * m.kcal, 0),
    1,
  );
  return (
    <>
      <BarraMacros macros={macros} className="h-5 border-2 border-ink" />
      <ul className="mt-4 grid flex-1 content-center gap-3">
        {MACROS.map((m) => {
          const kcal = macros[m.id] * m.kcal;
          return (
            <li key={m.id} className="flex items-center gap-3">
              <span
                aria-hidden
                className={cn(
                  "flex h-9 w-9 shrink-0 items-center justify-center border-2 border-ink font-display text-lg font-semibold",
                  m.tono,
                  m.id === "grasas" ? "text-[#1a1815]" : "text-white",
                )}
              >
                {m.letra}
              </span>
              <span className="flex-1 text-sm">{m.nombre}</span>
              <span className="font-mono text-xs text-ink/65">
                <span className="hidden sm:inline">{entero(kcal)} kcal, </span>
                {Math.round((kcal / total) * 100)}%
              </span>
              <span className="w-[4.5rem] text-right font-display text-2xl font-semibold tabular-nums">
                {entero(macros[m.id])}
                <span className="ml-1 font-mono text-xs font-normal text-ink/65">g</span>
              </span>
            </li>
          );
        })}
      </ul>
    </>
  );
}
