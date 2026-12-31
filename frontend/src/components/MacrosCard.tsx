import { motion } from "motion/react";

import { entero, num } from "@/lib/formato";
import { cn } from "@/lib/utils";
import type { Macros } from "@/types";

const FILAS = [
  { id: "proteinas", label: "Proteínas", kcalPorGramo: 4, color: "bg-proteinas" },
  { id: "grasas", label: "Grasas", kcalPorGramo: 9, color: "bg-grasas" },
  { id: "carbohidratos", label: "Carbohidratos", kcalPorGramo: 4, color: "bg-carbohidratos" },
] as const;

interface Props {
  macros: Macros;
  /** Con objetivo, las barras indican cuánto se cumple; sin él, el reparto. */
  objetivo?: Macros;
  sobrePanel?: boolean;
}

export function MacrosCard({ macros, objetivo, sobrePanel }: Props) {
  const total = Math.max(
    FILAS.reduce((s, f) => s + macros[f.id] * f.kcalPorGramo, 0),
    1,
  );
  const suave = sobrePanel ? "text-panel-suave" : "text-muted-foreground";

  return (
    <ul className="space-y-4">
      {FILAS.map(({ id, label, kcalPorGramo, color }) => {
        const kcal = macros[id] * kcalPorGramo;
        const pct = objetivo
          ? (macros[id] / Math.max(objetivo[id], 1)) * 100
          : (kcal / total) * 100;
        return (
          <li key={id}>
            <div className="flex flex-wrap items-baseline justify-between gap-x-3">
              <span className="font-semibold">{label}</span>
              <span className={cn("text-sm tabular-nums", suave)}>
                {objetivo
                  ? `${entero(macros[id])} de ${entero(objetivo[id])} g`
                  : `${entero(kcal)} kcal, ${entero(pct)} %`}
              </span>
            </div>
            <div className="mt-1.5 flex items-center gap-4">
              {!objetivo && (
                <span className="w-24 shrink-0 font-display text-2xl">{num(macros[id])} g</span>
              )}
              <div
                className={cn(
                  "h-2.5 grow overflow-hidden rounded-full",
                  sobrePanel ? "bg-white/15" : "bg-muted",
                )}
              >
                <motion.div
                  className={cn("h-full rounded-full", color)}
                  initial={false}
                  animate={{ width: `${Math.min(pct, 100)}%` }}
                  transition={{ type: "spring", stiffness: 120, damping: 20 }}
                />
              </div>
            </div>
          </li>
        );
      })}
    </ul>
  );
}
