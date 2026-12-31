import * as React from "react";
import { cva, type VariantProps } from "class-variance-authority";
import { Slot } from "radix-ui";

import { cn } from "@/lib/utils";

const buttonVariants = cva(
  "inline-flex shrink-0 items-center justify-center gap-2 rounded-full font-semibold whitespace-nowrap select-none " +
    "transition-[background-color,color,scale] active:scale-[0.97] disabled:pointer-events-none disabled:opacity-55 " +
    "[&_svg]:shrink-0 [&_svg]:size-[1.15em]",
  {
    variants: {
      variant: {
        primary: "bg-primary text-primary-foreground hover:bg-primary/88",
        yema: "bg-yema text-yema-tinta hover:bg-[#ffd769]",
        outline: "border-2 border-control bg-transparent hover:bg-muted",
        ghost: "hover:bg-muted",
      },
      size: {
        lg: "min-h-14 px-7 text-lg",
        md: "min-h-11 px-5 text-base",
        sm: "min-h-10 px-4 text-sm",
        icon: "size-11 text-lg",
      },
    },
    defaultVariants: { variant: "primary", size: "md" },
  },
);

interface ButtonProps
  extends React.ButtonHTMLAttributes<HTMLButtonElement>, VariantProps<typeof buttonVariants> {
  asChild?: boolean;
}

const Button = React.forwardRef<HTMLButtonElement, ButtonProps>(
  ({ className, variant, size, asChild = false, type = "button", ...props }, ref) => {
    const clases = cn(buttonVariants({ variant, size }), className);
    if (asChild) return <Slot.Root ref={ref} className={clases} {...props} />;
    return <button ref={ref} type={type} className={clases} {...props} />;
  },
);
Button.displayName = "Button";

export { Button };
