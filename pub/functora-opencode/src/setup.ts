import type { PluginContext, PluginEvent, SessionInfo } from "@opencode/plugin";
import { loadConfig, type PluginConfig } from "./config.js";
import { asRecord } from "./data.js";
import { createDesktopChannel } from "./desktop.js";
import {
  inputKeyOf,
  isInputResolution,
  kindOf,
  resolutionKeyOf,
  sessionIDOfEvent,
  SUBSCRIBED_EVENT_TYPES,
} from "./events.js";
import { eventBelongsToLocation } from "./location.js";
import {
  NOTIFICATION_EVENT,
  notificationFor,
  type NotificationKind,
  type NotificationMeta,
} from "./notification.js";
import { createNtfyChannel } from "./ntfy.js";
import {
  clearSessionControl,
  isObservedEvent,
  markContinuationPending,
  markContinuationRetrying,
  reduceSessionControl,
  suppressSessionContinuation,
  type ContinuationAction,
  type SessionControl,
  type SessionControls,
} from "./policy.js";
import { retryDelayMs } from "./retry.js";
import {
  autoContinueModeOf,
  setAutoContinueMode,
  type AutoContinueModes,
} from "./runtime.js";

const CONTINUE_TEXT = "continue";

type RetryKind = "backoff" | "delivery";

interface RetryRecord {
  readonly kind: RetryKind;
  readonly handle: ReturnType<typeof setTimeout>;
}

export async function setupFunctoraOpencode(
  ctx: PluginContext,
  config: PluginConfig = loadConfig(),
) {
  const controller = new AbortController();
  const project = ctx.location.directory.split("/").pop() ?? "agent";
  const projectPath = encodeURIComponent(ctx.location.directory);
  const desktop = createDesktopChannel(config.notify);
  const ntfy = createNtfyChannel(config, project, projectPath, controller.signal);

  let controls: SessionControls = new Map();
  let modes: AutoContinueModes = new Map();
  const notifiedKinds = new Map<string, Set<NotificationKind>>();
  const notifiedInputs = new Map<string, Set<string>>();
  const retries = new Map<string, RetryRecord>();
  const deliveryAttempts = new Map<string, number>();
  const continuationAttempts = new Map<string, number>();

  const cancelRetry = (sessionID: string): void => {
    const retry = retries.get(sessionID);
    if (!retry) return;
    clearTimeout(retry.handle);
    retries.delete(sessionID);
  };

  const clearSession = (sessionID: string): void => {
    controls = clearSessionControl(controls, sessionID);
    modes = setAutoContinueMode(modes, sessionID, "disabled");
    notifiedKinds.delete(sessionID);
    notifiedInputs.delete(sessionID);
    deliveryAttempts.delete(sessionID);
    continuationAttempts.delete(sessionID);
    cancelRetry(sessionID);
  };

  const kindsOf = (sessionID: string): Set<NotificationKind> => {
    const existing = notifiedKinds.get(sessionID);
    if (existing) return existing;
    const created = new Set<NotificationKind>();
    notifiedKinds.set(sessionID, created);
    return created;
  };

  const inputsOf = (sessionID: string): Set<string> => {
    const existing = notifiedInputs.get(sessionID);
    if (existing) return existing;
    const created = new Set<string>();
    notifiedInputs.set(sessionID, created);
    return created;
  };

  const scheduleRetry = (
    sessionID: string,
    kind: RetryKind,
    delay: number,
  ): void => {
    cancelRetry(sessionID);
    const handle = setTimeout(() => {
      void retryContinue(sessionID, kind);
    }, delay);
    retries.set(sessionID, { kind, handle });
  };

  const sendContinue = async (sessionID: string): Promise<void> => {
    try {
      await ctx.session.synthetic({
        sessionID,
        text: CONTINUE_TEXT,
        metadata: { source: "functora-opencode" },
      });
      controls = markContinuationPending(controls, sessionID);
      deliveryAttempts.delete(sessionID);
      cancelRetry(sessionID);
    } catch (error) {
      controls = markContinuationRetrying(controls, sessionID);
      const attempt = (deliveryAttempts.get(sessionID) ?? 0) + 1;
      deliveryAttempts.set(sessionID, attempt);
      const delay = retryDelayMs(attempt, config.autoContinue.retry);
      scheduleRetry(sessionID, "delivery", delay);
      console.error(
        `functora-opencode: could not continue session ${sessionID}, retrying in ${delay}ms:`,
        error,
      );
    }
  };

  const scheduleContinue = (sessionID: string): void => {
    const attempt = (continuationAttempts.get(sessionID) ?? 0) + 1;
    continuationAttempts.set(sessionID, attempt);
    const delay = retryDelayMs(attempt, config.autoContinue.retry);
    scheduleRetry(sessionID, "backoff", delay);
  };

  const retryContinue = async (
    sessionID: string,
    kind: RetryKind,
  ): Promise<void> => {
    retries.delete(sessionID);
    if (controller.signal.aborted) return;
    if (autoContinueModeOf(modes, sessionID) !== "enabled") return;
    const status = controls.get(sessionID)?.status;
    if (kind === "delivery" && status !== "continuation-retrying") return;
    if (
      kind === "backoff" &&
      status !== "continuation-pending" &&
      status !== "continuation-retrying"
    ) {
      return;
    }
    await sendContinue(sessionID);
  };

  const handleEvent = async (event: PluginEvent): Promise<void> => {
    const sessionID = sessionIDOfEvent(event);
    if (!sessionID) return;

    if (event.type === "session.deleted") {
      clearSession(sessionID);
      return;
    }

    const session = await ctx.session.get({ sessionID }).catch((error) => {
      console.error(
        `functora-opencode: could not locate session ${sessionID}:`,
        error,
      );
      return undefined;
    });
    if (!session || controller.signal.aborted) return;

    if (
      !eventBelongsToLocation(ctx.location, event.location, session.location)
    ) {
      clearSession(sessionID);
      return;
    }

    const mode = autoContinueModeOf(modes, sessionID);
    let action: ContinuationAction = "stop";

    if (isObservedEvent(event)) {
      const update = reduceSessionControl(controls, event, mode);
      controls = update.state;
      action = update.action;
    }

    const retry = retries.get(sessionID);
    const status = controls.get(sessionID)?.status;
    if (retry?.kind === "delivery" && status !== "continuation-retrying") {
      cancelRetry(sessionID);
      deliveryAttempts.delete(sessionID);
    }
    if (
      retry?.kind === "backoff" &&
      status !== "continuation-pending" &&
      status !== "continuation-retrying"
    ) {
      cancelRetry(sessionID);
    }

    if (event.type === "session.execution.started") {
      notifiedKinds.delete(sessionID);
      deliveryAttempts.delete(sessionID);
    }

    if (event.type === "session.execution.succeeded") {
      continuationAttempts.delete(sessionID);
    }

    if (isInputResolution(event)) {
      notifiedInputs.get(sessionID)?.delete(resolutionKeyOf(event));
      notifiedKinds.delete(sessionID);
    }

    if (action === "continue") {
      scheduleContinue(sessionID);
    }

    const kind = kindOf(event);
    if (!kind) return;
    if (!isMainSession(session) && kind !== "permission" && kind !== "form") {
      return;
    }
    if (config.events[NOTIFICATION_EVENT[kind]]?.enabled === false) return;

    const decision = notificationFor({
      kind,
      mode,
      action,
      continuing: isContinuing(controls.get(sessionID)),
      notified: kindsOf(sessionID),
      notifiedInputs: inputsOf(sessionID),
      inputKey: inputKeyOf(event),
    });
    if (!decision) return;

    kindsOf(sessionID).add(decision);
    if (decision === "permission" || decision === "form") {
      inputsOf(sessionID).add(inputKeyOf(event));
    }

    desktop.notify();
    await ntfy.notify(decision, metaOf(event, session));
  };

  await ctx.command.transform((editor) => {
    editor.add({
      name: "auto-continue-enable",
      description: "Enable automatic continuation for this session",
      execute: async ({ sessionID }) => {
        modes = setAutoContinueMode(modes, sessionID, "enabled");
      },
    });

    editor.add({
      name: "auto-continue-disable",
      description: "Disable automatic continuation for this session",
      execute: async ({ sessionID }) => {
        modes = setAutoContinueMode(modes, sessionID, "disabled");
        controls = suppressSessionContinuation(controls, sessionID);
        deliveryAttempts.delete(sessionID);
        continuationAttempts.delete(sessionID);
        cancelRetry(sessionID);
      },
    });
  });

  const eventTask = (async () => {
    try {
      for await (const event of ctx.event.subscribe({
        signal: controller.signal,
        types: [...SUBSCRIBED_EVENT_TYPES],
      })) {
        if (controller.signal.aborted) return;
        await handleEvent(event);
      }
    } catch (error) {
      if (!controller.signal.aborted) {
        console.error("functora-opencode: event stream failed:", error);
      }
    }
  })();

  return async () => {
    controller.abort();
    retries.forEach((retry) => clearTimeout(retry.handle));
    retries.clear();
    await eventTask;
  };
}

function isMainSession(session: SessionInfo): boolean {
  return !session.parentID;
}

function isContinuing(control: SessionControl | undefined): boolean {
  return (
    control?.status === "continuation-pending" ||
    control?.status === "continuation-running" ||
    control?.status === "continuation-retrying"
  );
}

function metaOf(event: PluginEvent, session: SessionInfo): NotificationMeta {
  const data = asRecord(event.data);
  const error = asRecord(data?.error);
  return {
    sessionID: sessionIDOfEvent(event),
    sessionName: sessionNameOf(data, session),
    error: typeof error?.message === "string" ? error.message : "",
    reason: typeof data?.reason === "string" ? data.reason : "",
    permissionType: typeof data?.action === "string" ? data.action : "",
  };
}

function sessionNameOf(
  data: Record<string, unknown> | undefined,
  session: SessionInfo,
): string {
  if (data) {
    if (typeof data.sessionName === "string") return data.sessionName;
    if (typeof data.session_name === "string") return data.session_name;
    if (typeof data.name === "string") return data.name;
    if (typeof data.title === "string") return data.title;
  }
  if (typeof session.name === "string") return session.name;
  if (typeof session.title === "string") return session.title;
  return "";
}
