import { HelpCircle } from "lucide-react";

import { Tooltip, TooltipContent, TooltipTrigger } from "@/components/ui/tooltip";

export function Ayuda({ sobre, children }: { sobre: string; children: React.ReactNode }) {
  return (
    <Tooltip>
      <TooltipTrigger asChild>
        <button
          type="button"
          aria-label={`Más información: ${sobre}`}
          className="relative inline-flex cursor-help items-center justify-center text-ember transition-colors before:absolute before:-inset-2.5 hover:text-clay focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember"
        >
          <HelpCircle size={14} strokeWidth={2.25} />
        </button>
      </TooltipTrigger>
      <TooltipContent>{children}</TooltipContent>
    </Tooltip>
  );
}
