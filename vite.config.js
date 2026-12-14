import { execSync } from "node:child_process";
import { relative, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";
import tailwindcss from "@tailwindcss/vite";
import { defineConfig } from "vite";

const projectRoot = fileURLToPath(new URL(".", import.meta.url));
const localServer = { host: "127.0.0.1", port: 4177, strictPort: true };

export default defineConfig({
  root: "public",
  publicDir: "static",
  base: "./",
  server: localServer,
  preview: localServer,
  build: {
    outDir: "../dist",
    emptyOutDir: true,
    rolldownOptions: {
      input: {
        landing: resolve(projectRoot, "public/index.html"),
        app: resolve(projectRoot, "public/app/index.html"),
      },
    },
  },
  plugins: [tailwindcss(), {
    name: "purescript-watch",
    apply: "serve",
    configureServer(server) {
      let timer;
      server.watcher.add(["src", "spago.yaml", "spago.lock"].map(path => resolve(projectRoot, path)));
      server.watcher.on("all", (_event, file) => {
        const path = relative(projectRoot, file).split(sep).join("/");
        if (!/^src\/.*\.(purs|js)$/.test(path) && !["spago.yaml", "spago.lock"].includes(path)) return;

        clearTimeout(timer);
        timer = setTimeout(() => {
          try {
            // Serialize builds; Vite refreshes the page when its bundle changes.
            execSync("npm run bundle", { cwd: projectRoot, stdio: "inherit" });
          } catch {
            server.config.logger.error("PureScript build failed. Fix the error and save again.");
          }
        }, 150);
      });
      server.httpServer?.once("close", () => clearTimeout(timer));
    },
  }],
});
