import { cn } from "@/lib/utils";

/** Papel de comanda, con los bordes cortados en zigzag. */
export function Papel({
  className,
  children,
  ...props
}: React.HTMLAttributes<HTMLDivElement> & { children: React.ReactNode }) {
  return (
    <div className="papel h-full" {...props}>
      <div className={cn("h-full px-4 py-6", className)}>{children}</div>
    </div>
  );
}

export function Linea({
  concepto,
  children,
  className,
}: {
  concepto: React.ReactNode;
  children: React.ReactNode;
  className?: string;
}) {
  return (
    <div className={cn("flex items-baseline gap-1.5", className)}>
      <dt>{concepto}</dt>
      <span aria-hidden className="guia -translate-y-0.5" />
      <dd className="text-right font-medium tabular-nums">{children}</dd>
    </div>
  );
}

export function Corte() {
  return <div aria-hidden className="my-3 border-t-2 border-dashed border-current opacity-30" />;
}

/** Barra de la que cuelgan las comandas en una cocina. */
export function Riel({ className }: { className?: string }) {
  return (
    <div aria-hidden className={cn("relative z-10 h-4 border-2 border-ink bg-panel", className)}>
      <div className="mt-[3px] h-[2px] bg-panel-ink/35" />
    </div>
  );
}
