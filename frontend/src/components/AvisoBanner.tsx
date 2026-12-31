import { AlertTriangle, Info, XCircle, type LucideIcon } from "lucide-react";

import { Alert, AlertDescription } from "@/components/ui/alert";
import type { Aviso } from "@/types";

const ICONS: Record<Aviso["nivel"], LucideIcon> = {
  info: Info,
  warning: AlertTriangle,
  danger: XCircle,
};

export function AvisoBanner({ aviso }: { aviso: Aviso }) {
  const Icon = ICONS[aviso.nivel];
  return (
    <Alert variant={aviso.nivel}>
      <Icon size={20} aria-hidden />
      <AlertDescription>{aviso.mensaje}</AlertDescription>
    </Alert>
  );
}
