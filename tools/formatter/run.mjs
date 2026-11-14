import { execFileSync, execSync } from "node:child_process";
import { globSync } from "node:fs";
import { fileURLToPath } from "node:url";

const [command, file] = process.argv.slice(2);

if (!file) {
  execSync("npm exec --no -- spago build --quiet", {
    cwd: fileURLToPath(new URL(".", import.meta.url)),
    stdio: ["ignore", 2, 2],
  });
}

if (command === "format" || file) {
  const { main } = await import("./output/Main/index.js");
  main();
} else {
  // Separate processes avoid worker-thread file descriptor failures on Node 24.
  const commands = command === "format-in-place" ? [command, "check"] : [command];
  for (const action of commands) {
    for (const path of globSync("src/**/*.purs")) {
      execFileSync(process.execPath, [fileURLToPath(import.meta.url), action, path], {
        stdio: "inherit",
      });
    }
  }
}
