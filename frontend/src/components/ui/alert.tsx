import * as React from "react";
import { cva, type VariantProps } from "class-variance-authority";

import { cn } from "@/lib/utils";

const alertVariants = cva(
  "flex w-full items-start gap-3 rounded-xl bg-card px-4 py-3.5 [&>svg]:mt-px [&>svg]:shrink-0",
  {
    variants: {
      variant: {
        info: "[&>svg]:text-info",
        warning: "bg-accent [&>svg]:text-aviso",
        danger: "border-2 border-destructive [&>svg]:text-destructive",
      },
    },
    defaultVariants: { variant: "info" },
  },
);

function Alert({
  className,
  variant,
  ...props
}: React.ComponentProps<"div"> & VariantProps<typeof alertVariants>) {
  return <div role="alert" className={cn(alertVariants({ variant }), className)} {...props} />;
}

function AlertDescription({ className, ...props }: React.ComponentProps<"p">) {
  return <p className={cn("max-w-[100ch] text-[0.95rem] leading-snug", className)} {...props} />;
}

export { Alert, AlertDescription };
