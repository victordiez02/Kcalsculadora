import { useId } from "react";

import { Ayuda } from "@/components/Ayuda";
import { Label } from "@/components/ui/label";
import { cn } from "@/lib/utils";

/** Etiqueta con ayuda opcional encima de cualquier control. */
export function Campo({
  etiqueta,
  ayuda,
  htmlFor,
  children,
  className,
}: {
  etiqueta: string;
  ayuda?: string;
  htmlFor?: string;
  children: React.ReactNode;
  className?: string;
}) {
  return (
    <div className={className}>
      <div className="mb-1.5 flex items-center gap-1.5">
        <Label htmlFor={htmlFor} className="mb-0">
          {etiqueta}
        </Label>
        {ayuda && <Ayuda sobre={etiqueta.toLowerCase()}>{ayuda}</Ayuda>}
      </div>
      {children}
    </div>
  );
}

export function CampoNumero({
  etiqueta,
  valor,
  onCambiar,
  limites,
  unidad,
}: {
  etiqueta: string;
  valor: number;
  onCambiar: (v: number) => void;
  limites: { min: number; max: number; step: number };
  unidad: string;
}) {
  const id = useId();
  const mal = !Number.isFinite(valor) || valor < limites.min || valor > limites.max;
  return (
    <div>
      <Label htmlFor={id}>{etiqueta}</Label>
      <div
        className={cn(
          "flex items-stretch border-2 border-ink bg-sand/50 transition focus-within:bg-surface focus-within:ring-2 focus-within:ring-ember",
          mal && "border-ember",
        )}
      >
        <input
          id={id}
          type="number"
          inputMode="decimal"
          value={Number.isFinite(valor) ? valor : ""}
          min={limites.min}
          max={limites.max}
          step={limites.step}
          aria-invalid={mal}
          aria-describedby={mal ? `${id}-error` : undefined}
          onChange={(e) => onCambiar(parseFloat(e.target.value))}
          className="min-h-[42px] w-full min-w-0 flex-1 bg-transparent px-3 font-mono text-lg focus:outline-none"
        />
        <span className="self-center border-l border-ink/20 px-3 font-mono text-xs text-ink/65">
          {unidad}
        </span>
      </div>
      {mal && (
        <p id={`${id}-error`} className="mt-1 text-xs font-medium text-clay">
          Entre {limites.min} y {limites.max}
        </p>
      )}
    </div>
  );
}
