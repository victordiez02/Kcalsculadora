import { Check, LoaderCircle } from "lucide-react";
import { motion } from "motion/react";

import { PASOS } from "@/api/dieta";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { PlatoIlustrado } from "@/components/plato/Plato";
import { cn } from "@/lib/utils";

/** Espera mientras se crea el menú: el plato se llena a la vez que los pasos. */
export function Preparando({ paso }: { paso: number }) {
  return (
    <Pantalla className="grid min-h-[70vh] items-center gap-10 md:grid-cols-2">
      <motion.div
        animate={{ rotate: paso * 12 }}
        transition={{ type: "spring", stiffness: 60, damping: 14 }}
        className="mx-auto w-full max-w-[22rem] md:max-w-none"
      >
        <PlatoIlustrado id="tofu-arroz" animado visibles={paso + 1} />
      </motion.div>
      <div>
        <Titulo>Cocinando tu semana</Titulo>
        <ol className="mt-8 space-y-4 text-lg" aria-live="polite">
          {PASOS.map((texto, i) => (
            <li
              key={texto}
              aria-current={i === paso ? "step" : undefined}
              className={cn("flex items-center gap-3", i > paso && "text-muted-foreground")}
            >
              <span
                className={cn(
                  "flex size-8 shrink-0 items-center justify-center rounded-full",
                  i < paso && "bg-primary text-primary-foreground",
                  i === paso && "bg-yema text-yema-tinta",
                  i > paso && "border-2",
                )}
              >
                {i < paso && <Check size={18} strokeWidth={3} aria-label="Hecho" />}
                {i === paso && <LoaderCircle size={18} className="animate-spin" aria-hidden />}
              </span>
              {texto}
            </li>
          ))}
        </ol>
      </div>
    </Pantalla>
  );
}
