import { defineConfig } from "vite";
import react from "@vitejs/plugin-react";
import type { Plugin } from "vite";

// The backend to proxy `/api` and `/sse` to during `npm run dev`.
const backend = process.env.ORCHESTRA_DASHBOARD_URL ?? "http://127.0.0.1:8080";

/**
 * Fail the build on a regex lookbehind, `(?<=` or `(?<!`, anywhere in the emitted JavaScript.
 * Safari before 16.4 cannot parse one, and a syntax error anywhere fails the whole bundle there;
 * the bundler does not lower it, so it would pass the build and leave those browsers a blank page.
 */
function noLookbehind(): Plugin {
  return {
    name: "no-lookbehind",
    generateBundle(_, bundle) {
      for (const [file, chunk] of Object.entries(bundle)) {
        if (chunk.type !== "chunk") continue;
        const at = chunk.code.search(/\(\?<[=!]/);
        if (at >= 0) {
          this.error(
            `${file}: regex lookbehind, unparseable before Safari 16.4: ` +
              chunk.code.slice(Math.max(0, at - 40), at + 40),
          );
        }
      }
    },
  };
}

export default defineConfig({
  plugins: [react(), noLookbehind()],
  build: {
    // Served by `orchestra dashboard --site web/dist`.
    outDir: "dist",
    emptyOutDir: true,
    // Vite fingerprints everything under `assets/`, which is what lets the Lean server cache
    // those immutably while never caching `index.html` (see `staticHead`).
    assetsDir: "assets",
    sourcemap: true,
  },
  server: {
    // Proxying rather than pointing the app at an absolute backend URL keeps the app
    // same-origin in development too. That matters: the session cookie is `SameSite=Strict`,
    // so a cross-origin dev setup would silently fail to authenticate in a way production
    // never would.
    proxy: {
      "/api": { target: backend, changeOrigin: false },
      "/sse": { target: backend, changeOrigin: false, ws: false },
    },
  },
});
