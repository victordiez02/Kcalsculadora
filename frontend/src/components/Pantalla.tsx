import type { ReactNode } from "react";

import { cn } from "@/lib/utils";

export function Pantalla({ children, className }: { children: ReactNode; className?: string }) {
  return (
    <div className={cn("mx-auto max-w-6xl px-4 pt-6 pb-16 sm:px-6 sm:pt-10", className)}>
      {children}
    </div>
  );
}

export function Titulo({ children, className }: { children: ReactNode; className?: string }) {
  return (
    <h1 tabIndex={-1} className={cn("font-display text-4xl leading-[1.05] sm:text-6xl", className)}>
      {children}
    </h1>
  );
}

/** Bloque de formulario: el tema a la izquierda y los campos a la derecha. */
export function Bloque({
  titulo,
  texto,
  children,
}: {
  titulo: string;
  texto: string;
  children: ReactNode;
}) {
  return (
    <section className="grid gap-6 border-t py-9 md:grid-cols-[15rem_1fr] md:gap-12 md:py-12">
      <div>
        <h2 className="font-display text-2xl leading-tight">{titulo}</h2>
        <p className="mt-2 text-muted-foreground">{texto}</p>
      </div>
      <div className="min-w-0 space-y-8">{children}</div>
    </section>
  );
}

export function Campo({
  titulo,
  ayuda,
  children,
}: {
  titulo: string;
  ayuda?: ReactNode;
  children: ReactNode;
}) {
  return (
    <div>
      <h3 className="mb-3 font-bold">
        {titulo} {ayuda}
      </h3>
      {children}
    </div>
  );
}
