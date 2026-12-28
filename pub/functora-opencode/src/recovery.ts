import { asRecord } from "./data.js";
import { retryDelayMs, type RetryOptions } from "./retry.js";

/** A regex pattern entry for fallback model matching. */
export interface RegexEntry {
  readonly source: string;
  readonly flags: string;
}

/** Fallback configuration supporting exact model refs and regex patterns. */
export interface FallbackConfig {
  /** Exact model references (provider/model-id[#variant]) or regex patterns. */
  readonly models: readonly (ModelRef | RegexEntry)[];
  /** Delay before switching to next model after consecutive failures. */
  readonly afterDelayMs: number;
}

/** Model reference (provider/model-id[#variant]). */
export interface ModelRef {
  readonly providerID: string;
  readonly id: string;
  readonly variant?: string;
}

/** Default delay before switching to next model. */
export const DEFAULT_AFTER_DELAY_MS = 60_000;

/** Normalize variant string ("default" becomes undefined). */
export function normalizeVariant(variant: string | undefined): string | undefined {
  return variant === undefined || variant === "default" ? undefined : variant;
}

/** Parse a model reference string like "provider/model-id#variant". */
export function parseModelRef(value: string): ModelRef | undefined {
  const separator = value.indexOf("/");
  if (separator <= 0) return undefined;
  const providerID = value.slice(0, separator);
  const rest = value.slice(separator + 1);
  const variantStart = rest.indexOf("#");
  const id = variantStart === -1 ? rest : rest.slice(0, variantStart);
  const variant =
    variantStart === -1 ? undefined : rest.slice(variantStart + 1);
  if (!id || providerID.includes("#")) return undefined;
  if (variant !== undefined && (!variant || variant.includes("#"))) {
    return undefined;
  }
  const normalized = normalizeVariant(variant);
  return normalized === undefined
    ? { providerID, id }
    : { providerID, id, variant: normalized };
}

/** Parse a model ref from an object record. */
export function modelRefFrom(value: unknown): ModelRef | undefined {
  if (typeof value !== "object" || value === null) return undefined;
  const record = value as Record<string, unknown>;
  const providerID = record.providerID;
  const id = record.id;
  const variant = record.variant;
  if (
    typeof providerID !== "string" ||
    providerID.length === 0 ||
    typeof id !== "string" ||
    id.length === 0
  ) {
    return undefined;
  }
  if (variant === undefined) return { providerID, id };
  if (typeof variant !== "string" || variant.length === 0) return undefined;
  const normalized = normalizeVariant(variant);
  return normalized === undefined
    ? { providerID, id }
    : { providerID, id, variant: normalized };
}

/** Helper: check if a model entry is a regex pattern. */
export function isRegexEntry(
  model: ModelRef | RegexEntry | undefined,
): model is RegexEntry {
  return (
    typeof model === "object" &&
    model !== null &&
    "source" in model &&
    "flags" in model
  );
}

/** Helper: create a key for a model ref (used for deduplication). */
export function modelKey(model: ModelRef): string {
  const base = `${model.providerID}/${model.id}`;
  const variant = normalizeVariant(model.variant);
  return variant === undefined ? base : `${base}#${variant}`;
}

/** Helper: create a key for a regex entry (used for deduplication). */
export function regexKey(entry: RegexEntry): string {
  return `regex:${entry.source.toLowerCase()}:${entry.flags.toLowerCase()}`;
}

/** Parse a regex pattern string like "/free/i". */
export function parseRegexPattern(value: string): RegexEntry | undefined {
  if (!value.startsWith("/")) return undefined;
  const body = value.slice(1);
  let closing = -1;
  for (let i = 0; i < body.length; i++) {
    if (body[i] === "\\") { i++; continue; }
    if (body[i] === "/") { closing = i; break; }
  }
  if (closing === -1) return undefined;
  const source = body.slice(0, closing);
  const flags = body.slice(closing + 1);
  if (source.length === 0 || !/^[gimsuy]*$/.test(flags)) return undefined;
  return { source, flags };
}

/** Expand a regex entry against available model info records. */
function expandRegex(
  entry: RegexEntry,
  available: readonly ModelInfo[],
): ModelRef[] {
  const matches: ModelRef[] = [];
  const regex = new RegExp(entry.source, entry.flags);
  for (const info of available) {
    // Match against provider/model ID (e.g., "opencode/deepseek-v4.1-flash-free")
    const providerModelID = `${info.providerID}/${info.modelID}`;
    // Match against model slug (modelID) and label/name.
    const matched =
      regex.test(providerModelID) ||
      regex.test(info.modelID) ||
      regex.test(info.name);
    if (matched) {
      const variant = normalizeVariant(info.variant);
      matches.push(
        variant === undefined
          ? { providerID: info.providerID, id: info.modelID }
          : { providerID: info.providerID, id: info.modelID, variant },
      );
    }
  }
  return matches;
}

/** Model info from the plugin's model catalog. */
export interface ModelInfo {
  readonly providerID: string;
  readonly modelID: string;
  readonly name: string;
  readonly variant?: string;
}

/** Normalize fallback configuration, supporting exact refs and regex patterns. */
export function normalizeFallbackConfig(value: unknown): FallbackConfig {
  const fallback = asRecord(value) ?? {};
  const models: (ModelRef | RegexEntry)[] = [];
  if (Array.isArray(fallback.models)) {
    for (const item of fallback.models) {
      if (typeof item !== "string") continue;
      if (item.startsWith("/")) {
        const regex = parseRegexPattern(item);
        if (regex) models.push(regex);
      } else {
        const model = parseModelRef(item);
        if (model) models.push(model);
      }
    }
  }

  // Preserve config order while deduplicating exact refs by model key
  // and regex entries by regex key.
  const ordered: (ModelRef | RegexEntry)[] = [];
  const exactSeen = new Set<string>();
  const regexSeen = new Set<string>();

  for (const model of models) {
    if (isRegexEntry(model)) {
      const key = regexKey(model);
      if (!regexSeen.has(key)) {
        ordered.push(model);
        regexSeen.add(key);
      }
    } else {
      const key = modelKey(model);
      if (key && !exactSeen.has(key)) {
        ordered.push(model);
        exactSeen.add(key);
      }
    }
  }

  return {
    models: ordered,
    afterDelayMs: positiveNumber(
      fallback.afterDelayMs,
      DEFAULT_AFTER_DELAY_MS,
    ),
  };
}

/** Create a session recovery ladder, expanding regex entries against available models. */
export function createRecovery(
  primary: ModelRef,
  config: FallbackConfig,
  available: readonly ModelInfo[] = [],
): SessionRecovery {
  const ladder: [ModelRef, ...ModelRef[]] = [primary];
  for (const entry of config.models) {
    if (isRegexEntry(entry)) {
      const matches = expandRegex(entry, available);
      for (const model of matches) {
        if (!ladder.some((existing) => sameModel(existing, model))) {
          ladder.push(model);
        }
      }
    } else {
      const model = entry;
      if (!ladder.some((existing) => sameModel(existing, model))) {
        ladder.push(model);
      }
    }
  }
  return { ladder, currentIndex: 0, failures: new Map() };
}

/** Session recovery state. */
export interface SessionRecovery {
  readonly ladder: readonly [ModelRef, ...ModelRef[]];
  readonly currentIndex: number;
  readonly failures: ReadonlyMap<string, ModelFailure>;
}

/** Model failure state tracking. */
export interface ModelFailure {
  readonly attempts: number;
  readonly cooldownUntil: number;
}

/** Recovery plan result. */
export interface RecoveryPlan {
  readonly state: SessionRecovery;
  readonly targetIndex: number;
  readonly target: ModelRef;
  readonly delayMs: number;
}

/** Success result after a model succeeds. */
export interface SuccessResult {
  readonly state: SessionRecovery;
  readonly preferredIndex?: number;
}

/** Positive number helper. */
function positiveNumber(value: unknown, fallback: number): number {
  return typeof value === "number" && Number.isFinite(value) && value > 0
    ? value
    : fallback;
}

/** Record a failure for the current model. */
export function recordFailure(
  state: SessionRecovery,
  now: number,
  retry: RetryOptions,
  afterDelayMs: number,
): RecoveryPlan {
  const model = currentModel(state);
  const attempts = attemptsOf(state, model) + 1;
  const delay = retryDelayMs(attempts, retry);
  const next = replaceFailure(state, model, {
    attempts,
    cooldownUntil: now + delay,
  });
  return planContinuation(next, now, retry, afterDelayMs);
}

/** Plan continuation after a failure or cooldown. */
export function planContinuation(
  state: SessionRecovery,
  now: number,
  retry: RetryOptions,
  afterDelayMs: number,
): RecoveryPlan {
  const index = state.currentIndex;
  const model = currentModel(state);
  const attempts = attemptsOf(state, model);
  const delay = attempts === 0 ? 0 : retryDelayMs(attempts, retry);

  if (delay < afterDelayMs) {
    const wakeAt = Math.max(now, cooldownUntil(state, model));
    const higherWake = state.ladder
      .slice(0, index)
      .map((candidate) => Math.max(now, cooldownUntil(state, candidate)))
      .reduce<number | undefined>(
        (earliest, candidate) =>
          earliest === undefined || candidate < earliest ? candidate : earliest,
        undefined,
      );
    if (higherWake !== undefined && higherWake <= wakeAt) {
      const targetIndex = eligibleIndex(state, higherWake) ?? index;
      return planAt(state, targetIndex, Math.max(0, higherWake - now));
    }
    return planAt(state, index, Math.max(0, wakeAt - now));
  }

  const ready = eligibleIndex(state, now);
  if (ready !== undefined) return planAt(state, ready, 0);
  const earliest = state.ladder
    .map((candidate) => cooldownUntil(state, candidate))
    .filter((until) => until > now)
    .reduce<number | undefined>(
      (minimum, until) =>
        minimum === undefined || until < minimum ? until : minimum,
      undefined,
    );
  const wakeAt = earliest ?? now;
  return planAt(
    state,
    eligibleIndex(state, wakeAt) ?? index,
    Math.max(0, wakeAt - now),
  );
}

/** Plan at a specific target index with a delay. */
function planAt(
  state: SessionRecovery,
  targetIndex: number,
  delayMs: number,
): RecoveryPlan {
  const target = state.ladder[targetIndex] ?? state.ladder[0];
  return { state, targetIndex, target, delayMs };
}

/** Restore failure state after a success. */
export function recordSuccess(
  state: SessionRecovery,
  now: number,
): SuccessResult {
  const cleaned = replaceFailure(state, currentModel(state), undefined);
  const preferredIndex = state.ladder
    .slice(0, state.currentIndex)
    .findIndex((model) => cooldownUntil(cleaned, model) <= now);
  return preferredIndex === -1
    ? { state: cleaned }
    : { state: cleaned, preferredIndex };
}

/** Get the current model from recovery state. */
export function currentModel(state: SessionRecovery): ModelRef {
  return state.ladder[state.currentIndex] ?? state.ladder[0];
}

/** Get the number of attempts for a model. */
function attemptsOf(state: SessionRecovery, model: ModelRef): number {
  return state.failures.get(modelKey(model))?.attempts ?? 0;
}

/** Get the cooldown expiry for a model. */
function cooldownUntil(state: SessionRecovery, model: ModelRef): number {
  return state.failures.get(modelKey(model))?.cooldownUntil ?? 0;
}

/** Find the first eligible model (not cooling down) at or after a given time. */
function eligibleIndex(state: SessionRecovery, at: number): number | undefined {
  const index = state.ladder.findIndex(
    (model) => cooldownUntil(state, model) <= at,
  );
  return index === -1 ? undefined : index;
}

/** Replace or delete a model's failure state. */
function replaceFailure(
  state: SessionRecovery,
  model: ModelRef,
  failure: ModelFailure | undefined,
): SessionRecovery {
  const failures = new Map(state.failures);
  const key = modelKey(model);
  if (failure) {
    failures.set(key, failure);
  } else {
    failures.delete(key);
  }
  return { ...state, failures };
}

/** Set the current index without changing the ladder. */
export function withCurrentIndex(
  state: SessionRecovery,
  currentIndex: number,
): SessionRecovery {
  return { ...state, currentIndex };
}

/** Find the first model (earlier in ladder) that is not cooling down. */
export function preferredModelIndex(
  state: SessionRecovery,
  now: number,
): number | undefined {
  const index = state.ladder
    .slice(0, state.currentIndex)
    .findIndex((model) => cooldownUntil(state, model) <= now);
  return index === -1 ? undefined : index;
}

/** Check if two model refs are the same. */
export function sameModel(left: ModelRef, right: ModelRef): boolean {
  return modelKey(left) === modelKey(right);
}