import { existsSync } from "node:fs";

const desktopCli = "/Applications/DeepSeek Harness.app/Contents/Resources/runtime/cli/bin/dsh";

export const dshCommand = existsSync(desktopCli) ? desktopCli : "dsh";
