import { Lightbulb } from "lucide-react";

import { AvisoBanner } from "@/components/AvisoBanner";
import { Alternativa } from "@/components/ResumenPlan";
import { Button } from "@/components/ui/button";
import {
  Dialog,
  DialogBody,
  DialogContent,
  DialogHeader,
  DialogTrigger,
} from "@/components/ui/dialog";
import type { CalculoOutput } from "@/types";

const GRAVEDAD = { danger: 0, warning: 1, info: 2 };

const porGravedad = (data: CalculoOutput) =>
  [...data.avisos].sort((a, b) => GRAVEDAD[a.nivel] - GRAVEDAD[b.nivel]);

/** El aviso más serio, siempre a la vista. Los informativos se quedan en los consejos. */
export function AvisoPrincipal({ data }: { data: CalculoOutput }) {
  const [aviso] = porGravedad(data);
  return aviso && aviso.nivel !== "info" ? <AvisoBanner aviso={aviso} /> : null;
}

export function Consejos({ data }: { data: CalculoOutput }) {
  const { ajuste_recomendado: ajuste } = data;
  const avisos = porGravedad(data);
  if (avisos.length === 0 && !ajuste) return null;
  return (
    <Dialog>
      <DialogTrigger asChild>
        <Button variant="ghost" size="sm">
          <Lightbulb size={18} /> {ajuste ? "Ajuste recomendado" : "Consejos"}
        </Button>
      </DialogTrigger>
      <DialogContent>
        <DialogHeader titulo="Consejos para tu plan">
          Según tu objetivo y tu composición corporal.
        </DialogHeader>
        <DialogBody className="space-y-3">
          {ajuste && <Alternativa ajuste={ajuste} />}
          {avisos.map((a) => (
            <AvisoBanner key={a.mensaje} aviso={a} />
          ))}
        </DialogBody>
      </DialogContent>
    </Dialog>
  );
}
