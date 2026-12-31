import * as React from "react";
import * as DialogPrimitive from "@radix-ui/react-dialog";
import { X } from "lucide-react";

import { cn } from "@/lib/utils";

const Dialog = DialogPrimitive.Root;
const DialogTrigger = DialogPrimitive.Trigger;
const DialogClose = DialogPrimitive.Close;

const DialogContent = React.forwardRef<
  React.ElementRef<typeof DialogPrimitive.Content>,
  React.ComponentPropsWithoutRef<typeof DialogPrimitive.Content>
>(({ className, children, ...props }, ref) => (
  <DialogPrimitive.Portal>
    <DialogPrimitive.Overlay className="fixed inset-0 z-50 bg-black/55 data-[state=open]:animate-in data-[state=closed]:animate-out data-[state=closed]:fade-out-0 data-[state=open]:fade-in-0" />
    <DialogPrimitive.Content
      ref={ref}
      className={cn(
        // En móvil sube desde abajo; en ordenador aparece centrado.
        "fixed inset-x-0 bottom-0 z-50 flex max-h-[88dvh] flex-col border-2 border-ink bg-surface duration-200 focus:outline-none",
        "sm:inset-auto sm:left-1/2 sm:top-1/2 sm:w-[calc(100vw-3rem)] sm:max-w-xl sm:-translate-x-1/2 sm:-translate-y-1/2 sm:shadow-notch",
        "data-[state=open]:animate-in data-[state=closed]:animate-out data-[state=closed]:fade-out-0 data-[state=open]:fade-in-0",
        "data-[state=open]:slide-in-from-bottom-8 sm:data-[state=open]:slide-in-from-left-1/2 sm:data-[state=open]:slide-in-from-top-[46%]",
        className,
      )}
      {...props}
    >
      {children}
      <DialogPrimitive.Close
        aria-label="Cerrar"
        className="absolute right-3 top-3 flex h-10 w-10 items-center justify-center text-ink/70 hover:bg-ink hover:text-sand focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember"
      >
        <X size={20} />
      </DialogPrimitive.Close>
    </DialogPrimitive.Content>
  </DialogPrimitive.Portal>
));
DialogContent.displayName = "DialogContent";

function DialogHeader({
  titulo,
  children,
}: {
  titulo: React.ReactNode;
  children?: React.ReactNode;
}) {
  return (
    <header className="shrink-0 border-b-2 border-ink/15 py-4 pl-5 pr-16 sm:pl-6">
      <DialogPrimitive.Title className="font-display text-2xl font-semibold leading-tight">
        {titulo}
      </DialogPrimitive.Title>
      {children && (
        <DialogPrimitive.Description className="mt-1 text-sm leading-relaxed text-ink/75">
          {children}
        </DialogPrimitive.Description>
      )}
    </header>
  );
}

/** Zona con scroll propio: el título y las acciones siempre quedan a la vista. */
function DialogBody({ className, ...props }: React.HTMLAttributes<HTMLDivElement>) {
  return <div className={cn("min-h-0 flex-1 overflow-y-auto p-5 sm:p-6", className)} {...props} />;
}

export { Dialog, DialogTrigger, DialogClose, DialogContent, DialogHeader, DialogBody };
