import * as React from "react";

import { cn } from "@/lib/utils";

const Card = React.forwardRef<HTMLDivElement, React.HTMLAttributes<HTMLDivElement>>(
  ({ className, ...props }, ref) => (
    <div
      ref={ref}
      className={cn(
        "bg-surface border-2 border-ink shadow-notchSm sm:shadow-notch rounded-none",
        className,
      )}
      {...props}
    />
  ),
);
Card.displayName = "Card";

export { Card };
