import assert from "node:assert/strict";
import test from "node:test";

import { normalizeFallbackConfig } from "../dist/config.js";
import {
  createRecovery,
  currentModel,
  modelKey,
  modelRefFrom,
  parseModelRef,
  planContinuation,
  preferredModelIndex,
  recordFailure,
  recordSuccess,
  withCurrentIndex,
} from "../dist/recovery.js";

const retry = { initialDelayMs: 5_000, factor: 2, maxDelayMs: 3_600_000 };
const afterDelay = 60_000;

const primary = { providerID: "free-api", id: "deepseek-ai/deepseek-v4" };
const first = { providerID: "backup", id: "glm-5.2" };
const second = { providerID: "llama-cpp", id: "self-hosted" };

const config = { models: [first, second], afterDelayMs: afterDelay };

test("parses provider, nested model id, and variant", () => {
  assert.deepEqual(parseModelRef("free-api/deepseek-ai/deepseek-v4#fast"), {
    providerID: "free-api",
    id: "deepseek-ai/deepseek-v4",
    variant: "fast",
  });
  assert.deepEqual(parseModelRef("llama-cpp/self-hosted"), {
    providerID: "llama-cpp",
    id: "self-hosted",
  });
});

test("treats the default variant as no variant", () => {
  assert.deepEqual(parseModelRef("free-api/model#default"), {
    providerID: "free-api",
    id: "model",
  });
  assert.equal(
    modelKey({ providerID: "free-api", id: "model", variant: "default" }),
    modelKey({ providerID: "free-api", id: "model" }),
  );
  assert.deepEqual(
    modelRefFrom({ providerID: "free-api", id: "model", variant: "default" }),
    { providerID: "free-api", id: "model" },
  );
});

test("rejects invalid model references", () => {
  for (const value of [
    "",
    "model",
    "/model",
    "provider/",
    "pro#vider/model",
    "provider/model#",
    "provider/model#a#b",
  ]) {
    assert.equal(parseModelRef(value), undefined, value);
  }
  assert.equal(modelRefFrom({ providerID: "p", id: "" }), undefined);
  assert.equal(modelRefFrom(undefined), undefined);
});

test("normalizes fallback configuration and ignores invalid models", () => {
  assert.deepEqual(
    normalizeFallbackConfig({
      models: [
        "free-api/deepseek-ai/deepseek-v4#fast",
        "invalid",
        "free-api/deepseek-ai/deepseek-v4#fast",
        42,
      ],
      afterDelayMs: 25,
    }),
    {
      models: [
        {
          providerID: "free-api",
          id: "deepseek-ai/deepseek-v4",
          variant: "fast",
        },
      ],
      afterDelayMs: 25,
    },
  );
  assert.deepEqual(normalizeFallbackConfig(undefined), {
    models: [],
    afterDelayMs: 60_000,
  });
});

test("builds a deduplicated priority ladder", () => {
  const state = createRecovery(primary, {
    models: [first, primary, second],
    afterDelayMs: afterDelay,
  });
  assert.deepEqual(state.ladder, [primary, first, second]);
  assert.equal(state.currentIndex, 0);
  assert.deepEqual(currentModel(state), primary);
});

test("keeps auto-continuing the current model below the fallback threshold", () => {
  let state = createRecovery(primary, config);

  let plan = recordFailure(state, 0, retry, afterDelay);
  assert.equal(plan.target.providerID, "free-api");
  assert.equal(plan.delayMs, 5_000);
  state = plan.state;

  plan = recordFailure(state, 5_000, retry, afterDelay);
  assert.equal(plan.target.providerID, "free-api");
  assert.equal(plan.delayMs, 10_000);
});

test("falls back to the next model when the delay reaches the threshold", () => {
  let state = createRecovery(primary, config);
  const failures = [0, 5_000, 15_000, 35_000, 75_000];
  let plan;
  for (const now of failures) {
    plan = recordFailure(state, now, retry, afterDelay);
    state = plan.state;
  }

  assert.equal(plan.target.providerID, "backup");
  assert.equal(plan.delayMs, 0);
  state = withCurrentIndex(state, plan.targetIndex);
  assert.equal(currentModel(state), first);

  plan = recordFailure(state, 75_000, retry, afterDelay);
  assert.equal(plan.target.providerID, "backup");
  assert.equal(plan.delayMs, 5_000);
});

test("promotes a higher-priority model when its cooldown expires earlier", () => {
  const state = {
    ladder: [primary, first],
    currentIndex: 1,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 5, cooldownUntil: 3_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 1, cooldownUntil: 5_000 },
      ],
    ]),
  };

  const plan = planContinuation(state, 0, retry, afterDelay);
  assert.equal(plan.target.providerID, "free-api");
  assert.equal(plan.delayMs, 3_000);

  const stillCooling = {
    ...state,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 5, cooldownUntil: 8_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 1, cooldownUntil: 5_000 },
      ],
    ]),
  };
  const stay = planContinuation(stillCooling, 0, retry, afterDelay);
  assert.equal(stay.target.providerID, "backup");
  assert.equal(stay.delayMs, 5_000);
});

test("waits for the earliest cooldown when every model is cooling", () => {
  const state = {
    ladder: [primary, first],
    currentIndex: 1,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 2, cooldownUntil: 25_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 3, cooldownUntil: 40_000 },
      ],
    ]),
  };

  const plan = planContinuation(state, 0, retry, 10_000);
  assert.equal(plan.target.providerID, "free-api");
  assert.equal(plan.delayMs, 25_000);
});

test("selects the highest-priority eligible model when a fallback threshold is reached", () => {
  const state = {
    ladder: [primary, first, second],
    currentIndex: 2,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 3, cooldownUntil: 40_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 3, cooldownUntil: 30_000 },
      ],
    ]),
  };
  const warmed = {
    ...state,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 3, cooldownUntil: 40_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 3, cooldownUntil: 30_000 },
      ],
      [
        `${second.providerID}/${second.id}`,
        { attempts: 3, cooldownUntil: 40_000 },
      ],
    ]),
  };

  const plan = planContinuation(warmed, 25_000, retry, 10_000);
  assert.equal(plan.target.providerID, "backup");
  assert.equal(plan.delayMs, 5_000);
});

test("resets the successful model and restores an eligible higher-priority model", () => {
  const state = {
    ladder: [primary, first],
    currentIndex: 1,
    failures: new Map([
      [
        `${primary.providerID}/${primary.id}`,
        { attempts: 2, cooldownUntil: 50_000 },
      ],
      [
        `${first.providerID}/${first.id}`,
        { attempts: 1, cooldownUntil: 80_000 },
      ],
    ]),
  };

  const early = recordSuccess(state, 40_000);
  assert.equal(early.preferredIndex, undefined);
  assert.equal(
    early.state.failures.has(`${first.providerID}/${first.id}`),
    false,
  );
  assert.equal(
    early.state.failures.has(`${primary.providerID}/${primary.id}`),
    true,
  );
  assert.equal(preferredModelIndex(early.state, 40_000), undefined);

  const recovered = recordSuccess(state, 50_000);
  assert.equal(recovered.preferredIndex, 0);
  assert.equal(preferredModelIndex(recovered.state, 50_000), 0);
});
