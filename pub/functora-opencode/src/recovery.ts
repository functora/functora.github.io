import { retryDelayMs, type RetryOptions } from "./retry.js";

export interface ModelRef {
  readonly providerID: string;
  readonly id: string;
  readonly variant?: string;
}

export interface FallbackConfig {
  readonly models: readonly ModelRef[];
  readonly afterDelayMs: number;
}

export const DEFAULT_AFTER_DELAY_MS = 60_000;

export interface ModelFailure {
  readonly attempts: number;
  readonly cooldownUntil: number;
}

export interface SessionRecovery {
  readonly ladder: readonly [ModelRef, ...ModelRef[]];
  readonly currentIndex: number;
  readonly failures: ReadonlyMap<string, ModelFailure>;
}

export interface RecoveryPlan {
  readonly state: SessionRecovery;
  readonly targetIndex: number;
  readonly target: ModelRef;
  readonly delayMs: number;
}

export interface SuccessResult {
  readonly state: SessionRecovery;
  readonly preferredIndex?: number;
}

function normalizeVariant(variant: string | undefined): string | undefined {
  return variant === undefined || variant === "default" ? undefined : variant;
}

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

export function modelKey(model: ModelRef): string {
  const base = `${model.providerID}/${model.id}`;
  const variant = normalizeVariant(model.variant);
  return variant === undefined ? base : `${base}#${variant}`;
}

export function sameModel(left: ModelRef, right: ModelRef): boolean {
  return modelKey(left) === modelKey(right);
}

export function createRecovery(
  primary: ModelRef,
  config: FallbackConfig,
): SessionRecovery {
  const ladder: [ModelRef, ...ModelRef[]] = [primary];
  for (const model of config.models) {
    if (!ladder.some((existing) => sameModel(existing, model))) {
      ladder.push(model);
    }
  }
  return { ladder, currentIndex: 0, failures: new Map() };
}

export function currentModel(state: SessionRecovery): ModelRef {
  return state.ladder[state.currentIndex] ?? state.ladder[0];
}

function cooldownUntil(state: SessionRecovery, model: ModelRef): number {
  return state.failures.get(modelKey(model))?.cooldownUntil ?? 0;
}

function attemptsOf(state: SessionRecovery, model: ModelRef): number {
  return state.failures.get(modelKey(model))?.attempts ?? 0;
}

function eligibleIndex(state: SessionRecovery, at: number): number | undefined {
  const index = state.ladder.findIndex(
    (model) => cooldownUntil(state, model) <= at,
  );
  return index === -1 ? undefined : index;
}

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

export function withCurrentIndex(
  state: SessionRecovery,
  currentIndex: number,
): SessionRecovery {
  return { ...state, currentIndex };
}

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

function planAt(
  state: SessionRecovery,
  targetIndex: number,
  delayMs: number,
): RecoveryPlan {
  const target = state.ladder[targetIndex] ?? state.ladder[0];
  return { state, targetIndex, target, delayMs };
}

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

export function preferredModelIndex(
  state: SessionRecovery,
  now: number,
): number | undefined {
  const index = state.ladder
    .slice(0, state.currentIndex)
    .findIndex((model) => cooldownUntil(state, model) <= now);
  return index === -1 ? undefined : index;
}
