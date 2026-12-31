import { CircleHelp } from "lucide-react";

import { Tooltip, TooltipContent, TooltipTrigger } from "@/components/ui/tooltip";

export function Ayuda({ sobre, children }: { sobre: string; children: React.ReactNode }) {
  return (
    <Tooltip>
      <TooltipTrigger asChild>
        <button
          type="button"
          aria-label={`Más información sobre ${sobre}`}
          className="-m-2 inline-flex cursor-help p-2 align-middle text-muted-foreground hover:text-foreground"
        >
          <CircleHelp size={17} aria-hidden />
        </button>
      </TooltipTrigger>
      <TooltipContent>{children}</TooltipContent>
    </Tooltip>
  );
}
