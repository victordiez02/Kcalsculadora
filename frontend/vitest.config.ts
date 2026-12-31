import { defineConfig, mergeConfig } from "vitest/config";

import viteConfig from "./vite.config";

export default mergeConfig(
  viteConfig,
  defineConfig({
    test: {
      environment: "jsdom",
      setupFiles: "./src/test/setup.ts",
      // Los tests no deben depender de lo que haya en frontend/.env.
      env: { VITE_API_URL: "", VITE_IA_ACTIVA: "true" },
    },
  }),
);
