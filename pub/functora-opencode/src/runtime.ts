export type AutoContinueMode = "disabled" | "enabled" | "infinite";

export type AutoContinueModes = ReadonlyMap<string, AutoContinueMode>;

export function autoContinueModeOf(
  modes: AutoContinueModes,
  sessionID: string,
): AutoContinueMode {
  return modes.get(sessionID) ?? "enabled";
}

export function setAutoContinueMode(
  modes: AutoContinueModes,
  sessionID: string,
  mode: AutoContinueMode,
): AutoContinueModes {
  const next = new Map(modes);
  next.set(sessionID, mode);
  return next;
}
