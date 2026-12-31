import { Check } from "lucide-react";
import { ToggleGroup } from "radix-ui";

interface Props {
  value: string[];
  onChange: (v: string[]) => void;
  items: readonly { id: string; label: string }[];
  "aria-label": string;
}

/** Selección múltiple con etiquetas. */
export function Chips({ value, onChange, items, "aria-label": ariaLabel }: Props) {
  return (
    <ToggleGroup.Root
      type="multiple"
      value={value}
      onValueChange={onChange}
      aria-label={ariaLabel}
      className="flex flex-wrap gap-2"
    >
      {items.map(({ id, label }) => (
        <ToggleGroup.Item
          key={id}
          value={id}
          className="group flex min-h-11 items-center gap-1.5 rounded-full border-2 border-border bg-card px-4 font-medium transition-colors hover:border-control data-[state=on]:border-primary data-[state=on]:bg-primary data-[state=on]:text-primary-foreground"
        >
          <Check
            size={16}
            strokeWidth={3}
            className="hidden group-data-[state=on]:block"
            aria-hidden
          />
          {label}
        </ToggleGroup.Item>
      ))}
    </ToggleGroup.Root>
  );
}
