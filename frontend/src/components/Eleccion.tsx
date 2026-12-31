import * as RadioGroupPrimitive from "@radix-ui/react-radio-group";
import { Check } from "lucide-react";

import { cn } from "@/lib/utils";

interface Opcion<T extends string> {
  id: T;
  label: string;
  hint?: string;
}

/** Opciones grandes para una pregunta que ocupa toda la ficha. */
export function Eleccion<T extends string>({
  etiqueta,
  valor,
  opciones,
  onCambiar,
  grande,
}: {
  etiqueta: string;
  valor: T;
  opciones: readonly Opcion<T>[];
  onCambiar: (v: T) => void;
  /** Etiquetas de una sola cifra. */
  grande?: boolean;
}) {
  return (
    <RadioGroupPrimitive.Root
      value={valor}
      onValueChange={(v) => onCambiar(v as T)}
      aria-label={etiqueta}
      className={cn(
        "grid gap-3 sm:gap-4",
        opciones.length === 4 ? "grid-cols-2" : "sm:grid-cols-3",
      )}
    >
      {opciones.map(({ id, label, hint }) => (
        <RadioGroupPrimitive.Item
          key={id}
          value={id}
          className={cn(
            "relative flex min-h-[84px] flex-col items-start justify-end gap-1 border-2 border-ink p-4 text-left transition-[transform,box-shadow,background-color] sm:min-h-[132px]",
            "focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember focus-visible:ring-offset-2 focus-visible:ring-offset-surface",
            "data-[state=checked]:-translate-x-0.5 data-[state=checked]:-translate-y-0.5 data-[state=checked]:bg-ember data-[state=checked]:text-white data-[state=checked]:shadow-notch",
            "data-[state=unchecked]:hover:bg-sand",
          )}
        >
          <RadioGroupPrimitive.Indicator className="absolute right-3 top-3">
            <Check size={22} strokeWidth={3} />
          </RadioGroupPrimitive.Indicator>
          <span
            className={cn(
              "font-display font-semibold leading-none",
              grande ? "text-5xl sm:text-6xl" : "text-2xl",
            )}
          >
            {label}
          </span>
          {hint && <span className="text-sm leading-snug">{hint}</span>}
        </RadioGroupPrimitive.Item>
      ))}
    </RadioGroupPrimitive.Root>
  );
}
