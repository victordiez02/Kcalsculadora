import * as React from "react";
import * as SliderPrimitive from "@radix-ui/react-slider";

import { cn } from "@/lib/utils";

const Slider = React.forwardRef<
  React.ElementRef<typeof SliderPrimitive.Root>,
  React.ComponentPropsWithoutRef<typeof SliderPrimitive.Root>
>(({ className, "aria-label": etiqueta, "aria-valuetext": texto, ...props }, ref) => (
  <SliderPrimitive.Root
    ref={ref}
    className={cn("relative flex h-8 w-full touch-none select-none items-center", className)}
    {...props}
  >
    <SliderPrimitive.Track className="relative h-2.5 w-full grow border-2 border-ink bg-ink/15">
      <SliderPrimitive.Range className="absolute h-full bg-ember/60" />
    </SliderPrimitive.Track>
    <SliderPrimitive.Thumb
      aria-label={etiqueta}
      aria-valuetext={texto}
      className="block h-6 w-6 cursor-grab border-2 border-ink bg-ember shadow-notchSm focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ink focus-visible:ring-offset-2 focus-visible:ring-offset-surface active:cursor-grabbing active:shadow-none"
    />
  </SliderPrimitive.Root>
));
Slider.displayName = "Slider";

export { Slider };
