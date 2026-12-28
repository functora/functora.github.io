import type { PluginEvent } from "@opencode/plugin";
import { asRecord, sessionIDOfData } from "./data.js";
import type { NotificationKind } from "./notification.js";

export const SUBSCRIBED_EVENT_TYPES = [
  "session.execution.started",
  "session.execution.succeeded",
  "session.execution.failed",
  "session.execution.interrupted",
  "session.step.started",
  "session.model.selected",
  "session.deleted",
  "session.idle",
  "session.status",
  "permission.asked",
  "permission.replied",
  "form.created",
  "form.replied",
  "form.cancelled",
] as const;

export function sessionIDOfEvent(event: PluginEvent): string {
  return sessionIDOfData(event.data);
}

export function kindOf(event: PluginEvent): NotificationKind | undefined {
  switch (event.type) {
    case "session.execution.succeeded":
      return "finished";
    case "session.execution.failed":
      return "failed";
    case "session.execution.interrupted":
      return "interrupted";
    case "permission.asked":
      return "permission";
    case "form.created":
      return "form";
    case "session.idle":
      return "idle";
    case "session.status":
      return statusIsIdle(event) ? "idle" : undefined;
    default:
      return undefined;
  }
}

export function inputKeyOf(event: PluginEvent): string {
  const data = asRecord(event.data);
  if (event.type === "permission.asked") {
    return typeof data?.id === "string" ? `permission:${data.id}` : "";
  }
  if (event.type === "form.created") {
    const form = asRecord(data?.form);
    return typeof form?.id === "string" ? `form:${form.id}` : "";
  }
  return "";
}

export function isInputResolution(event: PluginEvent): boolean {
  return (
    event.type === "permission.replied" ||
    event.type === "form.replied" ||
    event.type === "form.cancelled"
  );
}

export function resolutionKeyOf(event: PluginEvent): string {
  const data = asRecord(event.data);
  if (event.type === "permission.replied") {
    return typeof data?.requestID === "string"
      ? `permission:${data.requestID}`
      : "";
  }
  if (event.type === "form.replied" || event.type === "form.cancelled") {
    return typeof data?.id === "string" ? `form:${data.id}` : "";
  }
  return "";
}

function statusIsIdle(event: PluginEvent): boolean {
  const status = asRecord(asRecord(event.data)?.status);
  return status?.type === "idle";
}
