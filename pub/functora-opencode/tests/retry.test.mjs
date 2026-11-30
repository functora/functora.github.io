import assert from "node:assert/strict";
import test from "node:test";

import { DEFAULT_RETRY_OPTIONS, retryDelayMs } from "../dist/retry.js";

test("starts the retry delay at five seconds", () => {
  assert.equal(retryDelayMs(1), 5_000);
  assert.equal(retryDelayMs(2), 10_000);
  assert.equal(retryDelayMs(3), 20_000);
  assert.equal(retryDelayMs(4), 40_000);
});

test("caps the retry delay at one hour", () => {
  assert.equal(retryDelayMs(20), 3_600_000);
  assert.equal(retryDelayMs(1_000), 3_600_000);
});

test("honours custom retry options", () => {
  assert.equal(
    retryDelayMs(3, {
      initialDelayMs: 100,
      factor: 3,
      maxDelayMs: 1_000,
    }),
    900,
  );
  assert.equal(
    retryDelayMs(4, {
      initialDelayMs: 100,
      factor: 3,
      maxDelayMs: 1_000,
    }),
    1_000,
  );
});

test("exposes the default retry options", () => {
  assert.deepEqual(DEFAULT_RETRY_OPTIONS, {
    initialDelayMs: 5_000,
    factor: 2,
    maxDelayMs: 3_600_000,
  });
});
