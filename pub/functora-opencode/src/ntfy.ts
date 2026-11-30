import { render, substitute, type PluginConfig } from "./config.js";
import {
  NOTIFICATION_EVENT,
  type NotificationKind,
  type NotificationMeta,
} from "./notification.js";

const EVENT_ICONS: Record<string, string> = {
  "session.execution.succeeded": "✅",
  "session.execution.failed": "❌",
  "session.execution.interrupted": "🛑",
  "permission.asked": "❓",
  "form.created": "📝",
  "session.idle": "⏳",
};

const EVENT_TAGS: Record<string, string> = {
  "session.execution.succeeded": "white_check_mark",
  "session.execution.failed": "x",
  "session.execution.interrupted": "stop_sign",
  "permission.asked": "question",
  "form.created": "memo",
  "session.idle": "hourglass_flowing_sand",
};

const DESCRIPTIONS: Record<string, string> = {
  "session.execution.succeeded": "Finished.",
  "session.execution.failed": "{error}",
  "session.execution.interrupted": "{reason}",
  "permission.asked": "{permission_type}",
  "form.created": "Form pending.",
  "session.idle": "The agent has finished and is waiting for input.",
};

const TITLE = "{project}";

export interface NtfyChannel {
  notify(kind: NotificationKind, meta: NotificationMeta): Promise<void>;
}

export function createNtfyChannel(
  config: PluginConfig,
  project: string,
  projectPath: string,
  signal: AbortSignal,
): NtfyChannel {
  const server = substitute(config.ntfy.server);
  const topic = substitute(config.ntfy.topic);
  const url = `${server}/${topic}`;
  const token = config.ntfy.token;
  const priority = config.ntfy.priority;
  const deeplink = substitute(config.ntfy.deeplink);

  if (config.ntfy.enabled && !topic) {
    console.error(
      "functora-opencode: ntfy notifications are enabled but no topic is configured",
    );
  }

  const contextOf = (kind: NotificationKind) => ({
    project,
    icon: EVENT_ICONS[NOTIFICATION_EVENT[kind]] ?? "",
  });

  const titleOf = (kind: NotificationKind, sessionName: string): string => {
    if (sessionName) return sessionName;
    const rule = config.events[NOTIFICATION_EVENT[kind]];
    return render(rule?.title, contextOf(kind), TITLE);
  };

  const messageOf = (kind: NotificationKind, meta: NotificationMeta): string => {
    const event = NOTIFICATION_EVENT[kind];
    const rule = config.events[event];
    const fields = {
      sessionID: meta.sessionID,
      sessionName: meta.sessionName,
      error: meta.error,
      reason: meta.reason,
      permission_type: meta.permissionType,
    };
    const description = render(
      { value: DESCRIPTIONS[event] ?? "" },
      { ...contextOf(kind), ...fields },
      "",
    );
    const deeplinkURL =
      meta.sessionID && deeplink
        ? deeplink
            .replace("{sessionID}", meta.sessionID)
            .replace("{projectPath}", projectPath)
        : "";
    const defaultBody =
      deeplinkURL && description
        ? `[${description}](${deeplinkURL})`
        : [deeplinkURL, description].filter(Boolean).join(" ");
    return render(
      rule?.message,
      { ...contextOf(kind), ...fields, description },
      defaultBody,
    );
  };

  return {
    notify: async (kind, meta) => {
      if (!config.ntfy.enabled || !topic) return;
      const title = titleOf(kind, meta.sessionName);
      const headers: Record<string, string> = {
        Priority: priority,
        Markdown: "yes",
        Tags: EVENT_TAGS[NOTIFICATION_EVENT[kind]] ?? "",
      };
      if (title) headers["Title"] = title;
      if (token) headers["Authorization"] = `Bearer ${token}`;
      try {
        const response = await fetch(url, {
          method: "POST",
          headers,
          body: messageOf(kind, meta),
          signal,
        });
        if (!response.ok) {
          console.error(
            `functora-opencode: ntfy ${NOTIFICATION_EVENT[kind]} HTTP ${response.status}`,
          );
        }
      } catch (error) {
        if (!signal.aborted) {
          console.error(
            `functora-opencode: ntfy ${NOTIFICATION_EVENT[kind]} fetch failed:`,
            error,
          );
        }
      }
    },
  };
}
