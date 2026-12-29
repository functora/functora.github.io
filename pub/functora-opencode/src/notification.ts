import type { ContinuationAction } from "./policy.js";
import type { AutoContinueMode } from "./runtime.js";

export type NotificationKind =
  | "finished"
  | "failed"
  | "interrupted"
  | "permission"
  | "form"
  | "idle";

export const NOTIFICATION_EVENT: Record<NotificationKind, string> = {
  finished: "session.execution.succeeded",
  failed: "session.execution.failed",
  interrupted: "session.execution.interrupted",
  permission: "permission.asked",
  form: "form.created",
  idle: "session.idle",
};

export interface NotificationMeta {
  readonly sessionID: string;
  readonly sessionName: string;
  readonly error: string;
  readonly reason: string;
  readonly permissionType: string;
}

export interface NotificationRequest {
  readonly kind: NotificationKind;
  readonly mode: AutoContinueMode;
  readonly action: ContinuationAction;
  readonly continuing: boolean;
  readonly notified: ReadonlySet<NotificationKind>;
  readonly notifiedInputs: ReadonlySet<string>;
  readonly inputKey: string;
}

export function notificationFor(
  request: NotificationRequest,
): NotificationKind | undefined {
  switch (request.kind) {
    case "finished":
      if (request.mode === "infinite") {
        return undefined;
      }
      return request.notified.has("finished") ? undefined : "finished";
    case "failed":
      if (request.mode !== "disabled" && request.action !== "stop") {
        return undefined;
      }
      return request.notified.has("failed") ? undefined : "failed";
    case "interrupted":
      if (request.continuing || request.notified.has("interrupted")) {
        return undefined;
      }
      return "interrupted";
    case "permission":
    case "form":
      return request.notifiedInputs.has(request.inputKey)
        ? undefined
        : request.kind;
    case "idle":
      if (request.continuing || request.notified.size > 0) {
        return undefined;
      }
      return "idle";
  }
}
