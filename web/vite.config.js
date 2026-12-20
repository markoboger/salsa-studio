import { defineConfig } from "vite";
import { fileURLToPath } from "node:url";
import { execFile } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

const nodeModules = fileURLToPath(new URL("./node_modules/", import.meta.url));
const repoRoot = fileURLToPath(new URL("..", import.meta.url));
const pythonBin = fs.existsSync("/Users/markoboger/rgb-mocap-prototype/freemocap-venv/bin/python")
  ? "/Users/markoboger/rgb-mocap-prototype/freemocap-venv/bin/python"
  : "python3";

function salsaMlActiveLearningPlugin() {
  return {
    name: "salsa-ml-active-learning",
    configureServer(server) {
      server.middlewares.use("/api/ml/status", (_req, res) => {
        const metricsPath = path.join(repoRoot, "tools/ml/artifacts/metrics.json");
        res.setHeader("Content-Type", "application/json");
        if (fs.existsSync(metricsPath)) {
          res.end(fs.readFileSync(metricsPath, "utf8"));
        } else {
          res.statusCode = 404;
          res.end(JSON.stringify({ error: "No ML metrics trained yet" }));
        }
      });

      server.middlewares.use("/api/ml/retrain", (req, res) => {
        if (req.method !== "POST") {
          res.statusCode = 405;
          res.end(JSON.stringify({ error: "Use POST" }));
          return;
        }
        let body = "";
        req.on("data", (chunk) => { body += chunk; });
        req.on("end", () => {
          try {
            const parsed = JSON.parse(body || "{}");
            const corrections = Array.isArray(parsed.corrections) ? parsed.corrections : [];
            const labelsPath = path.join(repoRoot, "tools/ml/active_learning_labels.json");
            const pyMerge = [
              "-c",
              "import json, sys; from pathlib import Path; from tools.ml.active_learning import merge_active_learning_labels; merge_active_learning_labels(Path(sys.argv[1]), json.loads(sys.argv[2]))",
              labelsPath,
              JSON.stringify(corrections),
            ];
            execFile(pythonBin, pyMerge, { cwd: repoRoot }, (mergeErr) => {
              if (mergeErr) {
                res.statusCode = 500;
                res.setHeader("Content-Type", "application/json");
                res.end(JSON.stringify({ error: String(mergeErr) }));
                return;
              }
              execFile(pythonBin, ["-m", "tools.ml.train"], { cwd: repoRoot, maxBuffer: 4 * 1024 * 1024 }, (trainErr) => {
                res.setHeader("Content-Type", "application/json");
                if (trainErr) {
                  res.statusCode = 500;
                  res.end(JSON.stringify({ error: String(trainErr) }));
                  return;
                }
                const outPath = path.join(repoRoot, "web/public/mocap/step_classifier_predictions.json");
                res.statusCode = 200;
                res.end(fs.readFileSync(outPath, "utf8"));
              });
            });
          } catch (e) {
            res.statusCode = 400;
            res.setHeader("Content-Type", "application/json");
            res.end(JSON.stringify({ error: String(e) }));
          }
        });
      });
    },
  };
}

// Vite runs in web/, the sbt build lives one level up. The plugin asks sbt for the
// output directory of web/fastLinkJS (dev) or web/fullLinkJS (build).
export default defineConfig({
  plugins: [scalaJSPlugin({ cwd: "..", projectID: "web" }), salsaMlActiveLearningPlugin()],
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
