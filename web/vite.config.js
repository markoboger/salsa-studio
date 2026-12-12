import { defineConfig } from "vite";
import { fileURLToPath } from "node:url";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

const nodeModules = fileURLToPath(new URL("./node_modules/", import.meta.url));

// Vite runs in web/, the sbt build lives one level up. The plugin asks sbt for the
// output directory of web/fastLinkJS (dev) or web/fullLinkJS (build).
export default defineConfig({
  plugins: [scalaJSPlugin({ cwd: "..", projectID: "web" })],
  base: "./",
  resolve: {
    // The Scala.js output lives in modules/web/target, outside web/, so bare imports
    // such as "three" would not find web/node_modules on their own.
    alias: [
      { find: /^three$/, replacement: nodeModules + "three/build/three.module.js" },
      { find: /^three\/(.*)$/, replacement: nodeModules + "three/$1" },
    ],
  },
});
