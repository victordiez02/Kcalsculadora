import { useEffect, useState } from "react";
import { ArrowRight, Sparkles } from "lucide-react";
import { motion } from "motion/react";

import ejemplo from "@/datos/semana-ejemplo.json";
import { sinMovimiento } from "@/lib/formato";
import { cn } from "@/lib/utils";

const CAMBIO_MS = 4200;

/*
 * El fondo es un naranja algo más oscuro que `ember`: con blanco encima se lee bien en los dos temas.
 */

/** Sello que comparten todos los botones que ponen a trabajar a la IA. */
function SelloIA({ className }: { className?: string }) {
  return (
    <span
      className={cn(
        "inline-flex items-center gap-1.5 bg-[#3a3128] px-2 py-1 font-mono text-xs font-medium text-[#fffaf0]",
        className,
      )}
    >
      <Sparkles size={14} className="ia-destello text-ochre" aria-hidden /> IA
    </span>
  );
}

/** Impresora que va escribiendo platos: enseña lo que hará la IA antes de pulsar. */
function Impresora({ parada }: { parada: boolean }) {
  const [n, setN] = useState(0);
  useEffect(() => {
    if (parada || sinMovimiento()) return;
    const reloj = setInterval(() => setN((x) => (x + 1) % ejemplo.menus.length), CAMBIO_MS);
    return () => clearInterval(reloj);
  }, [parada]);
  const { dias, comidas } = ejemplo.menus[n];

  return (
    <span
      aria-hidden
      className="relative block w-[148px] shrink-0 self-stretch sm:w-[164px] lg:hidden xl:block alto:w-[180px]"
    >
      <span className="absolute inset-x-0 top-0 z-10 h-3 border-x-2 border-b-2 border-[#3a3128] bg-[#3a3128]" />
      <motion.span
        key={n}
        initial={{ y: "-70%" }}
        animate={{ y: 0 }}
        transition={{ duration: 1.5, ease: "linear" }}
        className="absolute inset-x-2 top-2 block"
      >
        <span className="papel block transition-transform duration-300 group-hover:translate-y-2 group-hover:-rotate-2">
          <span className="papel-hoja block px-3 pb-5 pt-4 text-left">
            <span className="block font-display text-base font-semibold leading-none">
              {dias[0]}
            </span>
            {comidas
              .filter((c) => c.nombre !== "Merienda")
              .map((c, i) => (
                <motion.span
                  key={c.nombre}
                  className="mt-2 block font-mono text-[11px] leading-[1.3] alto:mt-3 alto:text-xs"
                  initial={{ clipPath: "inset(0 100% 0 0)" }}
                  animate={{ clipPath: "inset(0 0% 0 0)" }}
                  transition={{ delay: 0.5 + i * 0.5, duration: 0.6, ease: "linear" }}
                >
                  {c.plato}
                </motion.span>
              ))}
          </span>
        </span>
      </motion.span>
    </span>
  );
}

/** La acción principal del plan: ocupa su propia pieza y es la única rellena de color. */
export function TarjetaIA({
  titulo,
  detalle,
  proximamente = false,
  onClick,
}: {
  titulo: string;
  detalle: string;
  /** Todavía no disponible: se ve lo que hará, pero no se puede pulsar. */
  proximamente?: boolean;
  onClick: () => void;
}) {
  return (
    <button
      type="button"
      onClick={onClick}
      disabled={proximamente}
      aria-label={proximamente ? `${titulo}. Próximamente` : titulo}
      className={cn(
        "group flex h-full min-h-[190px] w-full gap-4 overflow-hidden border-2 pl-4 pr-3 text-left sm:pl-5",
        proximamente
          ? "cursor-not-allowed border-dashed border-ember bg-ember/15 text-ink"
          : "border-ink bg-[#C2512A] text-white shadow-notchSm transition-[transform,box-shadow] active:translate-x-1 active:translate-y-1 active:shadow-none sm:shadow-notch",
        "focus-visible:outline-none focus-visible:ring-4 focus-visible:ring-ochre",
      )}
    >
      <span className="flex min-w-0 flex-1 flex-col items-start py-4 sm:py-5">
        <SelloIA />
        <span className="mt-3 font-display text-2xl font-semibold leading-[1.1] alto:text-[28px]">
          {titulo}
        </span>
        <span className="mt-2 text-sm leading-snug">{detalle}</span>
        {proximamente ? (
          <span className="mt-auto pt-3">
            <span className="inline-block -rotate-3 border-2 border-current px-2.5 py-1 font-mono text-sm font-medium uppercase tracking-wider text-[#a8431f] dark:text-ember">
              Próximamente
            </span>
          </span>
        ) : (
          <ArrowRight
            size={26}
            aria-hidden
            className="mt-auto transition-transform duration-300 group-hover:translate-x-2"
          />
        )}
      </span>
      <Impresora parada={proximamente} />
    </button>
  );
}

/** Versión de una línea, para el momento de llamar de verdad a la IA. */
export function BotonIA({ children, onClick }: { children: React.ReactNode; onClick: () => void }) {
  return (
    <button
      type="button"
      onClick={onClick}
      className={cn(
        "group flex min-h-[56px] w-full items-stretch sm:w-auto border-2 border-ink bg-[#C2512A] font-display text-lg font-semibold text-white shadow-notchSm sm:text-xl sm:shadow-notch",
        "transition-[transform,box-shadow] active:translate-x-1 active:translate-y-1 active:shadow-none",
        "focus-visible:outline-none focus-visible:ring-4 focus-visible:ring-ochre",
      )}
    >
      <SelloIA className="px-3 text-sm" />
      <span className="flex flex-1 items-center justify-center gap-2 px-4 sm:px-6">
        {children}
        <ArrowRight
          size={22}
          aria-hidden
          className="transition-transform duration-300 group-hover:translate-x-1"
        />
      </span>
    </button>
  );
}
