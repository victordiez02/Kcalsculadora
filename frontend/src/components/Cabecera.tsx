import { Fragment } from "react";
import { Moon, Sun } from "lucide-react";

import { GitHub, Marca } from "@/components/Marca";
import { Button } from "@/components/ui/button";
import type { Ruta } from "@/lib/use-ruta";
import { cn } from "@/lib/utils";

const PASOS = [
  { ruta: "datos", texto: "Datos" },
  { ruta: "plan", texto: "Plan" },
  { ruta: "cocina", texto: "Cocina" },
  { ruta: "menu", texto: "Menú" },
] as const;

interface Props {
  ruta: Ruta;
  disponibles: Record<Ruta, boolean>;
  bloqueada: boolean;
  onIr: (ruta: Ruta) => void;
  theme: "light" | "dark";
  onToggleTheme: () => void;
}

export function Cabecera({ ruta, disponibles, bloqueada, onIr, theme, onToggleTheme }: Props) {
  return (
    <header className="shrink-0 border-b-2 border-ink bg-sand">
      <div className="mx-auto flex h-14 max-w-[1360px] items-center justify-between gap-3 px-4 sm:px-6 lg:px-10">
        <button
          type="button"
          onClick={() => onIr("inicio")}
          disabled={bloqueada}
          className="hidden focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember sm:block"
          aria-label="Ir al inicio"
        >
          <Marca className="text-[26px]" />
        </button>

        <nav aria-label="Pasos">
          <ol className="flex items-center gap-1 sm:gap-2">
            {PASOS.map(({ ruta: destino, texto }, i) => {
              const actual = destino === ruta;
              return (
                <Fragment key={destino}>
                  {i > 0 && <li aria-hidden className="h-0.5 w-2 bg-ink/25 sm:w-5 lg:w-8" />}
                  <li>
                    <button
                      type="button"
                      disabled={bloqueada || !disponibles[destino]}
                      aria-current={actual ? "step" : undefined}
                      aria-label={texto}
                      onClick={() => onIr(destino)}
                      className={cn(
                        "group flex min-h-[44px] items-center gap-2 px-1 font-mono text-xs uppercase tracking-wider transition-colors",
                        "focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember disabled:cursor-not-allowed",
                        actual ? "text-ink" : "text-ink/65 enabled:hover:text-ink",
                        !disponibles[destino] && "opacity-50",
                      )}
                    >
                      <span
                        className={cn(
                          "flex h-7 w-7 items-center justify-center border-2 border-ink transition-colors",
                          actual
                            ? "bg-ember text-white"
                            : disponibles[destino]
                              ? "bg-ink text-sand"
                              : "bg-transparent",
                        )}
                      >
                        {i + 1}
                      </span>
                      <span className={cn(!actual && "hidden md:inline")}>{texto}</span>
                    </button>
                  </li>
                </Fragment>
              );
            })}
          </ol>
        </nav>

        <div className="flex items-center gap-2">
          <Button
            variant="ghost"
            size="icon"
            className="h-9 w-9"
            onClick={onToggleTheme}
            aria-label={theme === "dark" ? "Activar modo claro" : "Activar modo oscuro"}
          >
            {theme === "dark" ? <Moon size={16} /> : <Sun size={16} />}
          </Button>
          <a
            href="https://github.com/victordiez02/Kcalsculadora"
            target="_blank"
            rel="noreferrer"
            aria-label="Código en GitHub"
            className="hidden h-9 w-9 items-center justify-center text-ink/70 hover:text-ember focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember sm:flex"
          >
            <GitHub className="h-5 w-5" />
          </a>
        </div>
      </div>
    </header>
  );
}
