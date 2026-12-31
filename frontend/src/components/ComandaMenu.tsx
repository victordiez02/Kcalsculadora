import { ArrowRight } from "lucide-react";
import { motion } from "motion/react";

import { Linea, Papel } from "@/components/Comanda";
import { BarraMacros } from "@/components/MacrosCard";
import { entero } from "@/lib/formato";
import { cantidad } from "@/lib/menu";
import { cn } from "@/lib/utils";
import type { ComidaMenu, Macros, MenuDia } from "@/types";

const TINTA_ROJA = "text-[#a8431f]";

/** Cuelga del riel con un balanceo al entrar. */
export function Colgada({
  orden,
  className,
  children,
}: {
  orden: number;
  className?: string;
  children: React.ReactNode;
}) {
  return (
    <motion.div
      className={cn("-mt-2 origin-top", className)}
      initial={{ y: -40, rotate: orden % 2 ? -5 : 5, opacity: 0 }}
      animate={{ y: 0, rotate: 0, opacity: 1 }}
      transition={{
        delay: orden * 0.06,
        rotate: { type: "spring", stiffness: 120, damping: 7, delay: orden * 0.06 },
      }}
    >
      {children}
    </motion.div>
  );
}

function Total({ kcal, macros }: { kcal: number; macros: Macros }) {
  return (
    <div className="mt-auto border-t-2 border-dashed border-[#3a3128]/30 pt-2">
      <p className="mb-1.5 flex items-baseline justify-between font-mono text-xs">
        Total
        <span>
          <strong className="font-display text-xl font-semibold">{entero(kcal)}</strong> kcal
        </span>
      </p>
      <BarraMacros macros={macros} className="h-2" />
      <p className="mt-1.5 flex justify-between gap-1 whitespace-nowrap font-mono text-[11px] tracking-tight">
        <span>P {entero(macros.proteinas)}</span>
        <span>G {entero(macros.grasas)}</span>
        <span>C {entero(macros.carbohidratos)} g</span>
      </p>
    </div>
  );
}

/** Una comida con el peso de cada ingrediente. */
export function ComandaComida({
  comida,
  compacta,
}: {
  comida: ComidaMenu;
  /** Conserva la letra pequeña aunque sobre alto. */
  compacta?: boolean;
}) {
  return (
    <Papel className="flex flex-col pb-5 pt-7">
      <p className={cn("font-mono text-xs font-medium", TINTA_ROJA)}>{comida.nombre}</p>
      <h3
        className={cn(
          "mt-1.5 font-display text-xl font-semibold leading-[1.15]",
          !compacta && "alto:text-2xl alto:leading-[1.15]",
        )}
      >
        {comida.plato}
      </h3>
      <dl
        className={cn(
          "mb-4 mt-4 space-y-1.5 font-mono",
          compacta ? "text-xs" : "text-[13px] alto:space-y-3 alto:text-sm",
        )}
      >
        {comida.productos.map((p) => (
          <Linea key={p.ingrediente} concepto={p.ingrediente}>
            <span className="whitespace-nowrap">{cantidad(p)}</span>
          </Linea>
        ))}
      </dl>
      <Total kcal={comida.kcal} macros={comida.macros} />
    </Papel>
  );
}

/** Un día entero de un vistazo; al pulsarla se abre su detalle. */
export function ComandaDia({
  dia,
  menu,
  onAbrir,
}: {
  dia: string;
  menu: MenuDia;
  onAbrir: () => void;
}) {
  return (
    <button
      type="button"
      onClick={onAbrir}
      aria-label={`Ver el ${dia.toLowerCase()}`}
      className="group h-full w-full text-left transition-transform duration-200 hover:translate-y-1.5 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember"
    >
      <Papel className="flex flex-col px-3.5 pb-5 pt-7">
        <span className="flex items-center justify-between font-display text-xl font-semibold">
          {dia}
          <ArrowRight
            size={16}
            aria-hidden
            className={cn("transition-transform group-hover:translate-x-1", TINTA_ROJA)}
          />
        </span>
        <span className="mb-3 mt-1 flex flex-1 flex-col">
          {menu.comidas.map((c) => (
            <span
              key={c.nombre}
              className="flex flex-1 flex-col justify-center border-b border-[#3a3128]/15 py-1.5 last:border-b-0"
            >
              <span className={cn("block font-mono text-[11px]", TINTA_ROJA)}>{c.nombre}</span>
              <span className="mt-0.5 block text-sm leading-snug alto:text-[15px]">{c.plato}</span>
            </span>
          ))}
        </span>
        <Total kcal={menu.kcal} macros={menu.macros} />
      </Papel>
    </button>
  );
}
