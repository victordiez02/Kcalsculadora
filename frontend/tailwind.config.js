import animate from "tailwindcss-animate";

/** @type {import('tailwindcss').Config} */
export default {
  darkMode: "class",
  content: ["./index.html", "./src/**/*.{ts,tsx}"],
  theme: {
    extend: {
      screens: {
        // Ordenador con sitio de sobra en vertical.
        alto: { raw: "(min-width: 1024px) and (min-height: 800px)" },
      },
      colors: {
        // Tokens en CSS variables (rgb triplet) para soportar light/dark sin tocar componentes.
        sand: "rgb(var(--sand) / <alpha-value>)",
        ink: "rgb(var(--ink) / <alpha-value>)",
        surface: "rgb(var(--surface) / <alpha-value>)",
        ember: "rgb(var(--ember) / <alpha-value>)",
        ochre: "rgb(var(--ochre) / <alpha-value>)",
        clay: "rgb(var(--clay) / <alpha-value>)",
        sky: "rgb(var(--sky) / <alpha-value>)",
        panel: "rgb(var(--panel) / <alpha-value>)",
        "panel-ink": "rgb(var(--panel-ink) / <alpha-value>)",
        // Un color fijo por macro en toda la aplicación.
        proteinas: "#B05542",
        grasas: "#D4A852",
        carbohidratos: "#4C8059",
      },
      fontFamily: {
        display: ['"Fraunces"', "serif"],
        body: ['"Inter"', "system-ui", "sans-serif"],
        mono: ['"JetBrains Mono"', "ui-monospace", "monospace"],
      },
      keyframes: {
        "abre-acordeon": {
          from: { height: "0" },
          to: { height: "var(--radix-accordion-content-height)" },
        },
        "cierra-acordeon": {
          from: { height: "var(--radix-accordion-content-height)" },
          to: { height: "0" },
        },
      },
      animation: {
        "abre-acordeon": "abre-acordeon 0.2s ease-out",
        "cierra-acordeon": "cierra-acordeon 0.2s ease-out",
      },
      boxShadow: {
        notch: "4px 4px 0 0 rgb(var(--ink) / 1)",
        notchSm: "2px 2px 0 0 rgb(var(--ink) / 1)",
      },
    },
  },
  plugins: [animate],
};
