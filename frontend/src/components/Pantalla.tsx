import { cn } from "@/lib/utils";

/** Marco común: ocupa la ventana y reparte el alto entre sus hijos. */
export function Pantalla({
  className,
  children,
}: {
  className?: string;
  children: React.ReactNode;
}) {
  return (
    <div
      className={cn(
        "mx-auto flex w-full max-w-[1360px] flex-1 flex-col gap-4 px-4 py-5 sm:px-6 lg:gap-3 lg:px-10 lg:py-3 alto:gap-4 alto:py-5",
        className,
      )}
    >
      {children}
    </div>
  );
}

/** Recibe el foco al cambiar de pantalla, para que los lectores la anuncien. */
export function Titulo({ className, children }: { className?: string; children: React.ReactNode }) {
  return (
    <h1
      tabIndex={-1}
      className={cn(
        "font-display text-3xl font-semibold leading-tight tracking-tight focus:outline-none sm:text-4xl",
        className,
      )}
    >
      {children}
    </h1>
  );
}
