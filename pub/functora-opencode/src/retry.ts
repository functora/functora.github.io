export interface RetryOptions {
  readonly initialDelayMs: number;
  readonly factor: number;
  readonly maxDelayMs: number;
}

export const DEFAULT_RETRY_OPTIONS: RetryOptions = {
  initialDelayMs: 5_000,
  factor: 2,
  maxDelayMs: 3_600_000,
};

export function retryDelayMs(
  attempt: number,
  options: RetryOptions = DEFAULT_RETRY_OPTIONS,
): number {
  const exponent = Math.max(0, Math.floor(attempt) - 1);
  const delay = options.initialDelayMs * options.factor ** exponent;
  return Math.min(Math.round(delay), options.maxDelayMs);
}
