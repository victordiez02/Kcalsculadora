import * as React from "react";

import { cn } from "@/lib/utils";

const Card = React.forwardRef<HTMLDivElement, React.HTMLAttributes<HTMLDivElement>>(
  ({ className, ...props }, ref) => (
    <div
      ref={ref}
      className={cn(
        "rounded-none border-2 border-ink bg-surface shadow-notchSm sm:shadow-notch",
        className,
      )}
      {...props}
    />
  ),
);
Card.displayName = "Card";

export { Card };
