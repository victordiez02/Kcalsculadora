import {
  CalendarDays,
  CookingPot,
  Gauge,
  Moon,
  Sun,
  UserRound,
  type LucideIcon,
} from "lucide-react";
import { motion } from "motion/react";

import { IconoGithub, Marca } from "@/components/Marca";
import { Button } from "@/components/ui/button";
import type { Ruta } from "@/lib/use-ruta";
import { cn } from "@/lib/utils";

const ETAPAS: { ruta: Ruta; label: string; icono: LucideIcon }[] = [
  { ruta: "datos", label: "Datos", icono: UserRound },
  { ruta: "numeros", label: "Números", icono: Gauge },
  { ruta: "cocina", label: "Cocina", icono: CookingPot },
  { ruta: "semana", label: "Semana", icono: CalendarDays },
];

interface Props {
  ruta: Ruta;
  disponibles: Record<Ruta, boolean>;
  bloqueada: boolean;
  onIr: (ruta: Ruta) => void;
  theme: "light" | "dark";
  onToggleTheme: () => void;
}

export function Cabecera({ theme, onToggleTheme, ...nav }: Props) {
  const enPortada = nav.ruta === "inicio";
  return (
    <header className={cn("print:hidden", enPortada && "bg-portada text-portada-tinta")}>
      <div className="mx-auto flex max-w-6xl items-center justify-between gap-4 px-4 py-4 sm:px-6">
        <button
          type="button"
          onClick={() => nav.onIr("inicio")}
          disabled={nav.bloqueada}
          className="rounded-md"
        >
          <Marca />
        </button>
        {!enPortada && <Etapas {...nav} className="hidden md:block" id="arriba" />}
        <div className="flex">
          <Button
            variant="ghost"
            size="icon"
            className="hover:bg-current/10"
            onClick={onToggleTheme}
            aria-label={theme === "dark" ? "Activar modo claro" : "Activar modo oscuro"}
          >
            {theme === "dark" ? <Sun /> : <Moon />}
          </Button>
          <Button asChild variant="ghost" size="icon" className="hover:bg-current/10">
            <a
              href="https://github.com/victordiez02/Kcalsculadora"
              target="_blank"
              rel="noreferrer"
              aria-label="Código en GitHub"
            >
              <IconoGithub />
            </a>
          </Button>
        </div>
      </div>
    </header>
  );
}

/** En el móvil, las etapas van abajo, al alcance del pulgar. */
export function BarraInferior(props: Omit<Props, "theme" | "onToggleTheme">) {
  if (props.ruta === "inicio") return null;
  return (
    <div className="fixed inset-x-0 bottom-0 z-40 border-t bg-card px-2 pt-1.5 pb-[calc(0.375rem+env(safe-area-inset-bottom))] md:hidden print:hidden">
      <Etapas {...props} id="abajo" />
    </div>
  );
}

function Etapas({
  ruta,
  disponibles,
  bloqueada,
  onIr,
  className,
  id,
}: Omit<Props, "theme" | "onToggleTheme"> & { className?: string; id: string }) {
  return (
    <nav aria-label="Etapas" className={className}>
      <ol className="flex justify-around gap-1">
        {ETAPAS.map(({ ruta: destino, label, icono: Icono }) => {
          const actual = ruta === destino;
          return (
            <li key={destino} className="grow">
              <button
                type="button"
                onClick={() => onIr(destino)}
                disabled={bloqueada || !disponibles[destino]}
                aria-current={actual ? "step" : undefined}
                className={cn(
                  "relative flex min-h-12 w-full flex-col items-center justify-center gap-0.5 rounded-xl px-3 text-xs font-semibold transition-colors md:min-h-11 md:flex-row md:gap-2 md:rounded-full md:px-4 md:text-base",
                  "disabled:cursor-not-allowed disabled:opacity-45",
                  actual ? "text-yema-tinta" : "enabled:hover:bg-muted",
                )}
              >
                {actual && (
                  <motion.span
                    layoutId={`etapa-${id}`}
                    className="absolute inset-0 rounded-[inherit] bg-yema"
                    transition={{ type: "spring", stiffness: 380, damping: 32 }}
                  />
                )}
                <Icono size={19} className="relative" aria-hidden />
                <span className="relative">{label}</span>
              </button>
            </li>
          );
        })}
      </ol>
    </nav>
  );
}

export function Pie() {
  return (
    <footer className="border-t print:hidden">
      <div className="mx-auto flex max-w-6xl flex-col gap-4 px-4 pt-8 pb-28 text-muted-foreground sm:px-6 md:flex-row md:justify-between md:pb-8">
        <p className="max-w-[60ch]">
          Los cálculos son orientativos y no sustituyen a un profesional sanitario. Si tienes una
          enfermedad, estás embarazada o tomas medicación, consúltalo antes de cambiar tu dieta.
        </p>
        <p>
          Hecho por Víctor Díez.{" "}
          <a className="underline underline-offset-4" href="mailto:victordiezrecio@gmail.com">
            Escríbeme
          </a>
        </p>
      </div>
    </footer>
  );
}
