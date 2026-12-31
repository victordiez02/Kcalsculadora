import * as React from "react";
import * as RadioGroupPrimitive from "@radix-ui/react-radio-group";
import { motion } from "motion/react";

import { cn } from "@/lib/utils";

interface SegmentedItem<T extends string> {
  id: T;
  label: React.ReactNode;
  hint?: React.ReactNode;
  icon?: React.ReactNode;
}

interface SegmentedProps<T extends string> {
  value: T;
  onChange: (v: T) => void;
  items: readonly SegmentedItem<T>[];
  /** Nombre del grupo para lectores de pantalla. */
  label: string;
  activeTone?: "dark" | "ember";
  className?: string;
}

/** Opciones excluyentes; la marca se desliza hasta la elegida. */
export function Segmented<T extends string>({
  value,
  onChange,
  items,
  label,
  activeTone = "dark",
  className,
}: SegmentedProps<T>) {
  const marca = React.useId();
  return (
    <RadioGroupPrimitive.Root
      value={value}
      onValueChange={(v) => onChange(v as T)}
      aria-label={label}
      className={cn("grid border-2 border-ink bg-surface", className)}
      style={{ gridTemplateColumns: `repeat(${items.length}, minmax(0, 1fr))` }}
    >
      {items.map(({ id, label: texto, hint, icon }, i) => {
        const activo = value === id;
        return (
          <RadioGroupPrimitive.Item
            key={id}
            value={id}
            className={cn(
              "relative flex min-h-[46px] flex-col items-center justify-center gap-0.5 px-1 py-1.5 text-center transition-colors",
              // Dentro de un formulario Radix añade un input oculto: `last:` no serviría.
              i < items.length - 1 && "border-r-2 border-ink",
              "focus-visible:z-10 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember focus-visible:ring-offset-2 focus-visible:ring-offset-surface",
              activo ? (activeTone === "ember" ? "text-white" : "text-sand") : "hover:bg-sand/60",
            )}
          >
            {activo && (
              <motion.span
                layoutId={marca}
                className={cn("absolute inset-0", activeTone === "ember" ? "bg-ember" : "bg-ink")}
                transition={{ type: "spring", stiffness: 500, damping: 38 }}
              />
            )}
            {icon && <span className="relative">{icon}</span>}
            <span className="relative font-mono text-[11px] uppercase leading-tight tracking-wide sm:text-xs">
              {texto}
            </span>
            {hint && (
              <span className="relative hidden text-[11px] leading-tight opacity-80 sm:block">
                {hint}
              </span>
            )}
          </RadioGroupPrimitive.Item>
        );
      })}
    </RadioGroupPrimitive.Root>
  );
}
