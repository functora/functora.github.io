import { execFile } from "node:child_process";
import type { NotifyConfig } from "./config.js";

export interface DesktopChannel {
  notify(): void;
}

export function createDesktopChannel(config: NotifyConfig): DesktopChannel {
  return {
    notify: () => {
      if (!config.enabled) return;
      execFile(config.command, (error) => {
        if (error) {
          console.error(
            `functora-opencode: ${config.command} failed:`,
            error.message,
          );
        }
      });
    },
  };
}
