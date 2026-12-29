import type {
  HookRegistration,
  PluginContext,
  PluginEvent,
  SessionInfo,
  SessionModelRequestEvent,
  SessionPromptEvent,
  SessionRetryEvent,
} from "@opencode/plugin";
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
  type ContinuationReason,
  type SessionControl,
  type SessionControls,
} from "./policy.js";
import {
  createRecovery,
  currentModel,
  DEFAULT_AFTER_DELAY_MS,
  modelKey,
  modelRefFrom,
  planContinuation,
  recordFailure,
  sameModel,
  withCurrentIndex,
  type FallbackConfig,
  type ModelInfo,
  type ModelRef,
  type RecoveryPlan,
  type SessionRecovery,
} from "./recovery.js";
import { retryDelayMs } from "./retry.js";
import {
  autoContinueModeOf,
  setAutoContinueMode,
  type AutoContinueModes,
} from "./runtime.js";

const CONTINUE_TEXT = "continue";
export const INFINITE_CONTINUE_TEXT =
  "There is always something to improve, so do not stop here. " +
  "Continue implementing the user's goal in the best possible way, " +
  "aligned with the user's request, AGENTS.md, best practices, and common sense. " +
  "Only pause when you genuinely need required user input.";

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
  const fallbackConfig: FallbackConfig = config.autoContinue.fallback ?? {
    models: [],
    afterDelayMs: DEFAULT_AFTER_DELAY_MS,
  };
  const fallbackEnabled = fallbackConfig.models.length > 0;

  let controls: SessionControls = new Map();
  let modes: AutoContinueModes = new Map();
  let recoveries: ReadonlyMap<string, SessionRecovery> = new Map();
  let availableModels: readonly ModelInfo[] = [];
  const notifiedKinds = new Map<string, Set<NotificationKind>>();
  const notifiedInputs = new Map<string, Set<string>>();
  const retries = new Map<string, RetryRecord>();
  const deliveryAttempts = new Map<string, number>();
  const continuationAttempts = new Map<string, number>();
  const pendingTargets = new Map<string, ModelRef>();
  const pendingContinuations = new Map<string, ContinuationReason>();
  const requestKinds = new Map<
    string,
    Map<string, SessionModelRequestEvent["kind"]>
  >();
  const hookRegistrations: HookRegistration[] = [];

  const setRecovery = (sessionID: string, recovery: SessionRecovery): void => {
    const next = new Map(recoveries);
    next.set(sessionID, recovery);
    recoveries = next;
  };

  const loadAvailableModels = async (): Promise<void> => {
    const list = ctx.model?.list;
    if (!list) return;
    try {
      const result = await list();
      availableModels = result.data.map((model) => ({
        providerID: model.providerID,
        modelID: model.modelID,
        name: model.name,
        variant: model.variant,
      }));
    } catch (error) {
      console.error(
        "functora-opencode: could not list available models:",
        error,
      );
    }
  };

  const deleteRecovery = (sessionID: string): void => {
    if (!recoveries.has(sessionID)) return;
    const next = new Map(recoveries);
    next.delete(sessionID);
    recoveries = next;
  };

  const observeRecoveryModel = (sessionID: string, model: ModelRef): void => {
    if (!fallbackEnabled) return;
    const existing = recoveries.get(sessionID);
    if (!existing) {
      setRecovery(sessionID, createRecovery(model, fallbackConfig, availableModels));
      return;
    }
    if (!sameModel(currentModel(existing), model)) {
      setRecovery(sessionID, createRecovery(model, fallbackConfig, availableModels));
      pendingTargets.delete(sessionID);
    }
  };

  const cancelRetry = (sessionID: string): void => {
    const retry = retries.get(sessionID);
    if (!retry) return;
    clearTimeout(retry.handle);
    retries.delete(sessionID);
  };

  const cancelInfiniteContinuation = (sessionID: string): void => {
    if (pendingContinuations.get(sessionID) !== "infinite") return;
    pendingContinuations.delete(sessionID);
    const status = controls.get(sessionID)?.status;
    if (
      status === "continuation-pending" ||
      status === "continuation-retrying"
    ) {
      cancelRetry(sessionID);
      controls = clearSessionControl(controls, sessionID);
      deliveryAttempts.delete(sessionID);
      continuationAttempts.delete(sessionID);
      pendingTargets.delete(sessionID);
    }
  };

  const clearSession = (sessionID: string): void => {
    controls = clearSessionControl(controls, sessionID);
    modes = setAutoContinueMode(modes, sessionID, "disabled");
    notifiedKinds.delete(sessionID);
    notifiedInputs.delete(sessionID);
    deliveryAttempts.delete(sessionID);
    continuationAttempts.delete(sessionID);
    deleteRecovery(sessionID);
    pendingTargets.delete(sessionID);
    pendingContinuations.delete(sessionID);
    requestKinds.delete(sessionID);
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

  const commitRecoveryModel = (sessionID: string, target: ModelRef): void => {
    const latest = recoveries.get(sessionID);
    const index = latest?.ladder.findIndex((model) => sameModel(model, target));
    if (latest && index !== undefined && index >= 0) {
      setRecovery(sessionID, withCurrentIndex(latest, index));
    }
  };

  const switchRecoveryModel = async (
    sessionID: string,
    target: ModelRef,
  ): Promise<void> => {
    const before = recoveries.get(sessionID);
    commitRecoveryModel(sessionID, target);
    try {
      await ctx.session.switchModel({ sessionID, model: target });
    } catch (error) {
      const current = recoveries.get(sessionID);
      if (
        before &&
        current &&
        current.ladder === before.ladder &&
        sameModel(currentModel(current), target)
      ) {
        setRecovery(sessionID, withCurrentIndex(current, before.currentIndex));
      }
      throw error;
    }
  };

  const sendContinue = async (sessionID: string): Promise<void> => {
    try {
      const target = pendingTargets.get(sessionID);
      const recovery = recoveries.get(sessionID);
      if (
        fallbackEnabled &&
        target &&
        recovery &&
        !sameModel(currentModel(recovery), target)
      ) {
        await switchRecoveryModel(sessionID, target);
      }
      const text =
        pendingContinuations.get(sessionID) === "infinite"
          ? INFINITE_CONTINUE_TEXT
          : CONTINUE_TEXT;
      await ctx.session.synthetic({
        sessionID,
        text,
        metadata: { source: "functora-opencode" },
      });
      pendingTargets.delete(sessionID);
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
    pendingTargets.delete(sessionID);
    const attempt = (continuationAttempts.get(sessionID) ?? 0) + 1;
    continuationAttempts.set(sessionID, attempt);
    const delay = retryDelayMs(attempt, config.autoContinue.retry);
    scheduleRetry(sessionID, "backoff", delay);
  };

  const scheduleRecoveryContinue = (
    sessionID: string,
    plan: RecoveryPlan,
  ): void => {
    pendingTargets.set(sessionID, plan.target);
    scheduleRetry(sessionID, "backoff", plan.delayMs);
  };

  const restoreBeforePrompt = async (
    event: SessionPromptEvent,
  ): Promise<void> => {
    if (!fallbackEnabled || controller.signal.aborted) return;
    if (autoContinueModeOf(modes, event.sessionID) === "disabled") return;
    const session = await ctx.session
      .get({ sessionID: event.sessionID })
      .catch((error) => {
        console.error(
          `functora-opencode: could not locate session ${event.sessionID}:`,
          error,
        );
        return undefined;
      });
    if (!session) return;
    const actual = modelRefFrom(session.model);
    const existing = recoveries.get(event.sessionID);
    if (!existing) {
      if (actual) {
        setRecovery(
          event.sessionID,
          createRecovery(actual, fallbackConfig, availableModels),
        );
      }
      return;
    }
    if (actual && !sameModel(currentModel(existing), actual)) {
      setRecovery(
        event.sessionID,
        createRecovery(actual, fallbackConfig, availableModels),
      );
      pendingTargets.delete(event.sessionID);
    }
  };

  const onModelRequest = (event: SessionModelRequestEvent): void => {
    const model = modelRefFrom(event.model);
    if (model && (event.kind === "primary" || event.kind === "compaction")) {
      const kinds = requestKinds.get(event.sessionID) ?? new Map();
      kinds.set(modelKey(model), event.kind);
      requestKinds.set(event.sessionID, kinds);
    }
    if (!fallbackEnabled || controller.signal.aborted) return;
    if (event.kind !== "primary" || !model) return;
    observeRecoveryModel(event.sessionID, model);
  };

  const onRetry = (event: SessionRetryEvent): void => {
    if (!fallbackEnabled || controller.signal.aborted) return;
    if (autoContinueModeOf(modes, event.sessionID) === "disabled") return;
    const model = modelRefFrom(event.model);
    if (!model) return;
    if (requestKinds.get(event.sessionID)?.get(modelKey(model)) !== "primary") {
      return;
    }
    observeRecoveryModel(event.sessionID, model);
    event.decision = { retry: false };
  };

  const registerHooks = async (): Promise<void> => {
    if (!fallbackEnabled) return;
    hookRegistrations.push(
      await ctx.session.hook("model.request", onModelRequest),
    );
    hookRegistrations.push(await ctx.session.hook("retry", onRetry));
    hookRegistrations.push(
      await ctx.session.hook("prompt", restoreBeforePrompt),
    );
  };

  const retryContinue = async (
    sessionID: string,
    kind: RetryKind,
  ): Promise<void> => {
    retries.delete(sessionID);
    if (controller.signal.aborted) return;
    const selectedMode = autoContinueModeOf(modes, sessionID);
    if (selectedMode === "disabled") return;
    const status = controls.get(sessionID)?.status;
    if (kind === "delivery" && status !== "continuation-retrying") return;
    if (
      kind === "backoff" &&
      status !== "continuation-pending" &&
      status !== "continuation-retrying"
    ) {
      return;
    }
    const reason = pendingContinuations.get(sessionID) ?? "failure";
    if (reason === "infinite" && selectedMode !== "infinite") {
      pendingContinuations.delete(sessionID);
      if (
        status === "continuation-pending" ||
        status === "continuation-retrying"
      ) {
        controls = clearSessionControl(controls, sessionID);
      }
      deliveryAttempts.delete(sessionID);
      continuationAttempts.delete(sessionID);
      pendingTargets.delete(sessionID);
      return;
    }
    await sendContinue(sessionID);
  };

  const handleEvent = async (event: PluginEvent): Promise<void> => {
    const sessionID = sessionIDOfEvent(event);
    if (!sessionID) return;
    if (
      !fallbackEnabled &&
      (event.type === "session.step.started" ||
        event.type === "session.model.selected")
    ) {
      return;
    }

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

    if (fallbackEnabled && event.type === "session.model.selected") {
      const model = modelRefFrom(asRecord(event.data)?.model);
      if (model) observeRecoveryModel(sessionID, model);
    }
    if (fallbackEnabled && event.type === "session.step.started") {
      const model = modelRefFrom(asRecord(event.data)?.model);
      if (model) observeRecoveryModel(sessionID, model);
    }
    if (fallbackEnabled && !recoveries.has(sessionID)) {
      const model = modelRefFrom(session.model);
      if (model) setRecovery(sessionID, createRecovery(model, fallbackConfig, availableModels));
    }

    const mode = autoContinueModeOf(modes, sessionID);
    const previousStatus = controls.get(sessionID)?.status;
    let action: ContinuationAction = "stop";
    let reason: ContinuationReason = "failure";

    if (isObservedEvent(event)) {
      const update = reduceSessionControl(controls, event, mode);
      controls = update.state;
      action = update.action;
      if (update.reason) {
        reason = update.reason;
      }
    }

    const retry = retries.get(sessionID);
    const status = controls.get(sessionID)?.status;
    if (retry?.kind === "delivery" && status !== "continuation-retrying") {
      cancelRetry(sessionID);
      deliveryAttempts.delete(sessionID);
      pendingTargets.delete(sessionID);
      pendingContinuations.delete(sessionID);
    }
    if (
      retry?.kind === "backoff" &&
      status !== "continuation-pending" &&
      status !== "continuation-retrying"
    ) {
      cancelRetry(sessionID);
      pendingTargets.delete(sessionID);
      pendingContinuations.delete(sessionID);
    }

    if (event.type === "session.execution.started") {
      notifiedKinds.delete(sessionID);
      deliveryAttempts.delete(sessionID);
      pendingContinuations.delete(sessionID);
      if (fallbackEnabled) {
        const wasContinuation =
          previousStatus === "continuation-pending" ||
          previousStatus === "continuation-retrying" ||
          previousStatus === "continuation-running";
        if (!wasContinuation) {
          pendingTargets.delete(sessionID);
        }
      }
    }

    if (event.type === "session.execution.succeeded") {
      continuationAttempts.delete(sessionID);
      pendingTargets.delete(sessionID);
    }

    if (event.type === "session.execution.interrupted" && fallbackEnabled) {
      pendingTargets.delete(sessionID);
    }

    if (isInputResolution(event)) {
      notifiedInputs.get(sessionID)?.delete(resolutionKeyOf(event));
      notifiedKinds.delete(sessionID);
    }

    let recoveryPlan: RecoveryPlan | undefined;
    if (
      fallbackEnabled &&
      event.type === "session.execution.failed" &&
      mode !== "disabled" &&
      action !== "stop"
    ) {
      const recovery = recoveries.get(sessionID);
      if (recovery) {
        recoveryPlan = recordFailure(
          recovery,
          Date.now(),
          config.autoContinue.retry,
          fallbackConfig.afterDelayMs,
        );
        setRecovery(sessionID, recoveryPlan.state);
      }
    }

    if (action === "continue") {
      pendingContinuations.set(sessionID, reason);
      const recovery = fallbackEnabled ? recoveries.get(sessionID) : undefined;
      if (recovery) {
        if (recoveryPlan) {
          scheduleRecoveryContinue(sessionID, recoveryPlan);
        } else if (event.type !== "session.execution.failed") {
          const plan = planContinuation(
            recovery,
            Date.now(),
            config.autoContinue.retry,
            fallbackConfig.afterDelayMs,
          );
          setRecovery(sessionID, plan.state);
          scheduleRecoveryContinue(sessionID, plan);
        }
      } else {
        scheduleContinue(sessionID);
      }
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
        const previous = autoContinueModeOf(modes, sessionID);
        modes = setAutoContinueMode(modes, sessionID, "enabled");
        if (previous === "infinite") {
          cancelInfiniteContinuation(sessionID);
        }
      },
    });

    editor.add({
      name: "auto-continue-infinite",
      description: "Enable infinite automatic continuation for this session",
      execute: async ({ sessionID }) => {
        modes = setAutoContinueMode(modes, sessionID, "infinite");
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
        pendingTargets.delete(sessionID);
        pendingContinuations.delete(sessionID);
        deleteRecovery(sessionID);
        requestKinds.delete(sessionID);
        cancelRetry(sessionID);
      },
    });
  });

  await registerHooks();
  await loadAvailableModels();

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
    await Promise.all(
      hookRegistrations.map(async (registration) => {
        try {
          await registration.dispose();
        } catch (error) {
          console.error("functora-opencode: could not dispose hook:", error);
        }
      }),
    );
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
