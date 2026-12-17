import { defineConfig } from "vite";
import { fileURLToPath } from "node:url";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

// Spike: the motion capture viewer is its own Scala.js project (mocapSpike) and page (mocap.html), so the studio
// (index.html, project web) is unchanged. Run: npx vite --config vite.mocap.config.js --port 5174, open /mocap.html.
const nodeModules = fileURLToPath(new URL("./node_modules/", import.meta.url));

export default defineConfig({
  plugins: [scalaJSPlugin({ cwd: "..", projectID: "mocapSpike" })],
  base: "./",
  build: { outDir: "dist-mocap", rollupOptions: { input: "mocap.html" } },
  resolve: {
    alias: [
      { find: /^three$/, replacement: nodeModules + "three/build/three.module.js" },
      { find: /^three\/(.*)$/, replacement: nodeModules + "three/$1" },
    ],
  },
});
