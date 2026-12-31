import React from "react";
import ReactDOM from "react-dom/client";
import { MotionConfig } from "motion/react";

import "@fontsource/caprasimo/latin.css";
import "@fontsource-variable/hanken-grotesk/wght.css";

import App from "./App";
import { TooltipProvider } from "@/components/ui/tooltip";
import "./index.css";

ReactDOM.createRoot(document.getElementById("root")!).render(
  <React.StrictMode>
    <MotionConfig reducedMotion="user">
      <TooltipProvider delayDuration={150} skipDelayDuration={0}>
        <App />
      </TooltipProvider>
    </MotionConfig>
  </React.StrictMode>,
);
