import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { asRecord } from "./data.js";
import {
  DEFAULT_AFTER_DELAY_MS,
  modelKey,
  parseModelRef,
  type FallbackConfig,
} from "./recovery.js";
import { DEFAULT_RETRY_OPTIONS, type RetryOptions } from "./retry.js";

export interface ContentTemplate {
  readonly value?: string;
}

export interface EventRule {
  readonly enabled?: boolean;
  readonly title?: ContentTemplate;
  readonly message?: ContentTemplate;
}

export interface NotifyConfig {
  readonly enabled: boolean;
  readonly command: string;
}

export interface NtfyConfig {
  readonly enabled: boolean;
  readonly server: string;
  readonly topic: string;
  readonly token?: string;
  readonly priority: string;
  readonly deeplink: string;
}

export interface AutoContinueConfig {
  readonly retry: RetryOptions;
  readonly fallback: FallbackConfig;
}

export interface PluginConfig {
  readonly notify: NotifyConfig;
  readonly ntfy: NtfyConfig;
  readonly events: Readonly<Record<string, EventRule>>;
  readonly autoContinue: AutoContinueConfig;
}

export const CONFIG_DIRECTORY = process.env.XDG_CONFIG_HOME
  ? join(process.env.XDG_CONFIG_HOME, "opencode")
  : join(homedir(), ".config", "opencode");

export const CONFIG_PATH = join(CONFIG_DIRECTORY, "functora-opencode.json");

export const DEFAULT_DEEPLINK =
  "opencodemobile://session/{sessionID}?project={projectPath}";

export const DEFAULT_CONFIG: PluginConfig = {
  notify: { enabled: true, command: "notify-user" },
  ntfy: {
    enabled: false,
    server: "https://ntfy.sh",
    topic: "",
    priority: "default",
    deeplink: DEFAULT_DEEPLINK,
  },
  events: {},
  autoContinue: {
    retry: DEFAULT_RETRY_OPTIONS,
    fallback: { models: [], afterDelayMs: DEFAULT_AFTER_DELAY_MS },
  },
};

export function loadConfig(): PluginConfig {
  let raw: string;
  try {
    raw = readFileSync(CONFIG_PATH, "utf-8");
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code !== "ENOENT") {
      console.error(
        `functora-opencode: could not read ${CONFIG_PATH}:`,
        error,
      );
    }
    return DEFAULT_CONFIG;
  }
  try {
    return normalizeConfig(JSON.parse(raw));
  } catch (error) {
    console.error(
      `functora-opencode: could not parse ${CONFIG_PATH}:`,
      error,
    );
    return DEFAULT_CONFIG;
  }
}

export function substitute(value: string): string {
  return value
    .replace(/\{env:([^}]+)\}/g, (_match, name) => process.env[name] ?? "")
    .replace(/\{file:([^}]+)\}/g, (_match, filePath) => {
      const resolved = filePath.startsWith("/")
        ? filePath
        : filePath.startsWith("~")
          ? join(homedir(), filePath.slice(1))
          : join(CONFIG_DIRECTORY, filePath);
      try {
        return readFileSync(resolved, "utf-8").trim();
      } catch {
        return "";
      }
    });
}

export function render(
  template: ContentTemplate | undefined,
  context: Readonly<Record<string, string>>,
  fallback: string,
): string {
  let rendered = substitute(template?.value ?? fallback);
  for (const [key, value] of Object.entries(context)) {
    rendered = rendered.replace(new RegExp(`{${key}}`, "g"), value);
  }
  return rendered;
}

function normalizeConfig(value: unknown): PluginConfig {
  const root = asRecord(value) ?? {};
  const notify = asRecord(root.notify) ?? {};
  const ntfy = asRecord(root.ntfy) ?? {};
  const autoContinue = asRecord(root.autoContinue) ?? {};
  const retry = asRecord(autoContinue.retry) ?? {};
  return {
    notify: {
      enabled: notify.enabled !== false,
      command:
        typeof notify.command === "string" && notify.command.length > 0
          ? notify.command
          : "notify-user",
    },
    ntfy: {
      enabled: ntfy.enabled === true,
      server:
        typeof ntfy.server === "string" ? ntfy.server : "https://ntfy.sh",
      topic: typeof ntfy.topic === "string" ? ntfy.topic : "",
      token: typeof ntfy.token === "string" ? ntfy.token : undefined,
      priority:
        typeof ntfy.priority === "string" ? ntfy.priority : "default",
      deeplink:
        typeof ntfy.deeplink === "string" ? ntfy.deeplink : DEFAULT_DEEPLINK,
    },
    events: normalizeEvents(root.events),
    autoContinue: {
      retry: normalizeRetry(retry),
      fallback: normalizeFallbackConfig(autoContinue.fallback),
    },
  };
}

export function normalizeFallbackConfig(value: unknown): FallbackConfig {
  const fallback = asRecord(value) ?? {};
  const models = Array.isArray(fallback.models)
    ? fallback.models.flatMap((item) => {
        if (typeof item !== "string") return [];
        const model = parseModelRef(item);
        return model ? [model] : [];
      })
    : [];
  const unique = new Map(models.map((model) => [modelKey(model), model]));
  return {
    models: [...unique.values()],
    afterDelayMs: positiveNumber(fallback.afterDelayMs, DEFAULT_AFTER_DELAY_MS),
  };
}

function normalizeEvents(value: unknown): Record<string, EventRule> {
  const events = asRecord(value);
  if (!events) return {};
  return Object.fromEntries(
    Object.entries(events).map(([name, rule]) => [
      name,
      normalizeEventRule(rule),
    ]),
  );
}

function normalizeEventRule(value: unknown): EventRule {
  const rule = asRecord(value) ?? {};
  return {
    enabled: rule.enabled !== false,
    title: normalizeTemplate(rule.title),
    message: normalizeTemplate(rule.message),
  };
}

function normalizeTemplate(value: unknown): ContentTemplate | undefined {
  const template = asRecord(value);
  if (!template) return undefined;
  return {
    value: typeof template.value === "string" ? template.value : undefined,
  };
}

function normalizeRetry(value: Record<string, unknown>): RetryOptions {
  return {
    initialDelayMs: positiveNumber(
      value.initialDelayMs,
      DEFAULT_RETRY_OPTIONS.initialDelayMs,
    ),
    factor: positiveNumber(value.factor, DEFAULT_RETRY_OPTIONS.factor),
    maxDelayMs: positiveNumber(
      value.maxDelayMs,
      DEFAULT_RETRY_OPTIONS.maxDelayMs,
    ),
  };
}

function positiveNumber(value: unknown, fallback: number): number {
  return typeof value === "number" && Number.isFinite(value) && value > 0
    ? value
    : fallback;
}
