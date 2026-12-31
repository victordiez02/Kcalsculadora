import type { ReactNode } from "react";
import type { LucideIcon } from "lucide-react";
import { RadioGroup } from "radix-ui";

import { cn } from "@/lib/utils";

export interface Opcion<T extends string> {
  id: T;
  label: string;
  hint?: ReactNode;
  icono?: LucideIcon;
}

interface Props<T extends string> {
  value: T;
  onChange: (v: T) => void;
  items: readonly Opcion<T>[];
  "aria-label": string;
  /** Clases de la rejilla, p. ej. `grid-cols-3`. */
  className?: string;
}

/** Elección única entre opciones visibles. */
export function Opciones<T extends string>({
  value,
  onChange,
  items,
  className,
  "aria-label": ariaLabel,
}: Props<T>) {
  return (
    <RadioGroup.Root
      value={value}
      onValueChange={(v) => onChange(v as T)}
      aria-label={ariaLabel}
      className={cn("grid gap-2", className)}
    >
      {items.map(({ id, label, hint, icono: Icono }) => (
        <RadioGroup.Item
          key={id}
          value={id}
          aria-label={label}
          className={cn(
            "flex min-h-12 items-center gap-3 rounded-xl border-2 border-border bg-card px-4 py-2.5 text-left transition-colors hover:border-control",
            "data-[state=checked]:border-yema-tinta data-[state=checked]:bg-yema data-[state=checked]:text-yema-tinta dark:data-[state=checked]:border-yema",
          )}
        >
          {Icono && <Icono size={22} className="shrink-0" aria-hidden />}
          <span className="min-w-0 leading-tight">
            <span className="block font-semibold">{label}</span>
            {hint && <span className="mt-0.5 block text-sm opacity-80">{hint}</span>}
          </span>
        </RadioGroup.Item>
      ))}
    </RadioGroup.Root>
  );
}
