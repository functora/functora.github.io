import assert from "node:assert/strict";
import test from "node:test";

import { setupFunctoraOpencode } from "../dist/setup.js";

const LOCATION = "/tmp/functora-opencode-test";

const PRIMARY = { providerID: "opencode", id: "deepseek-ai/deepseek-v4" };
const FIRST = { providerID: "backup", id: "glm-5.2" };
const SECOND = { providerID: "llama-cpp", id: "self-hosted" };

const config = () => ({
  notify: { enabled: false, command: "notify-user" },
  ntfy: {
    enabled: true,
    server: "https://ntfy.test",
    topic: "topic",
    priority: "default",
    deeplink: "opencodemobile://session/{sessionID}?project={projectPath}",
  },
  events: {},
  autoContinue: {
    retry: { initialDelayMs: 5, factor: 2, maxDelayMs: 20 },
  },
});

const fallbackConfig = (
  fallback,
  retry = { initialDelayMs: 5, factor: 2, maxDelayMs: 100 },
) => ({
  ...config(),
  autoContinue: { retry, fallback },
});

const stepStarted = (sessionID, model) => ({
  type: "session.step.started",
  data: { sessionID, model },
});

function createHarness({ failSynthetic = 0, failSwitchModel = 0, model } = {}) {
  const commands = new Map();
  const hooks = new Map();
  const disposedHooks = [];
  const queuedEvents = [];
  const syntheticCalls = [];
  const switchModelCalls = [];
  const requests = [];
  let currentModel = model;
  let sessionGets = 0;
  let eventResolver;
  let remainingFailures = failSynthetic;
  let remainingSwitchFailures = failSwitchModel;
  const originalFetch = globalThis.fetch;

  globalThis.fetch = async (url, init) => {
    requests.push({ url: String(url), body: init?.body });
    return new Response("", { status: 200 });
  };

  const emitEvent = (event) => {
    if (eventResolver) {
      const resolve = eventResolver;
      eventResolver = undefined;
      resolve(event);
    } else {
      queuedEvents.push(event);
    }
  };

  const ctx = {
    location: {
      directory: LOCATION,
      project: {
        id: "project_test",
        directory: LOCATION,
        canonical: LOCATION,
      },
    },
    command: {
      transform: async (callback) => {
        callback({
          add: (definition) => commands.set(definition.name, definition),
        });
        return { dispose: async () => {} };
      },
    },
    session: {
      get: async () => {
        sessionGets += 1;
        return {
          location: { directory: LOCATION },
          ...(currentModel ? { model: currentModel } : {}),
        };
      },
      switchModel: async (input) => {
        switchModelCalls.push(input);
        if (remainingSwitchFailures > 0) {
          remainingSwitchFailures -= 1;
          throw new Error("model switch failed");
        }
        currentModel = input.model;
        emitEvent({
          type: "session.model.selected",
          data: { sessionID: input.sessionID, model: input.model },
        });
      },
      hook: async (name, callback) => {
        hooks.set(name, callback);
        return {
          dispose: async () => {
            if (hooks.get(name) === callback) hooks.delete(name);
            disposedHooks.push(name);
          },
        };
      },
      synthetic: async (input) => {
        syntheticCalls.push(input);
        if (remainingFailures > 0) {
          remainingFailures -= 1;
          throw new Error("delivery failed");
        }
      },
    },
    event: {
      subscribe: ({ signal } = {}) => ({
        async *[Symbol.asyncIterator]() {
          while (!signal?.aborted) {
            const event = queuedEvents.length
              ? queuedEvents.shift()
              : await new Promise((resolve) => {
                  eventResolver = resolve;
                  signal?.addEventListener(
                    "abort",
                    () => {
                      eventResolver = undefined;
                      resolve(undefined);
                    },
                    { once: true },
                  );
                });
            if (!event) return;
            yield event;
          }
        },
      }),
    },
  };

  return {
    ctx,
    commands,
    hooks,
    disposedHooks,
    syntheticCalls,
    switchModelCalls,
    requests,
    get model() {
      return currentModel;
    },
    get sessionGets() {
      return sessionGets;
    },
    setModel(next) {
      currentModel = next;
    },
    emit: emitEvent,
    restore() {
      globalThis.fetch = originalFetch;
    },
  };
}

async function waitUntil(predicate, timeout = 2000) {
  const deadline = Date.now() + timeout;
  while (!predicate()) {
    if (Date.now() >= deadline) {
      throw new Error("timed out waiting for the expected state");
    }
    await new Promise((resolve) => setTimeout(resolve, 2));
  }
}

async function executeEnableCommand(harness, sessionID) {
  const command = harness.commands.get("auto-continue-enable");
  assert.ok(command);
  await command.execute({
    sessionID,
    delivery: "steer",
  });
}

async function executeDisableCommand(harness, sessionID) {
  const command = harness.commands.get("auto-continue-disable");
  assert.ok(command);
  await command.execute({
    sessionID,
    delivery: "steer",
  });
}

async function executeInfiniteCommand(harness, sessionID) {
  const command = harness.commands.get("auto-continue-infinite");
  assert.ok(command);
  await command.execute({
    sessionID,
    delivery: "steer",
  });
}

const failed = (sessionID) => ({
  type: "session.execution.failed",
  data: { sessionID, error: { message: "boom" } },
});

const succeeded = (sessionID) => ({
  type: "session.execution.succeeded",
  data: { sessionID },
});

const started = (sessionID) => ({
  type: "session.execution.started",
  data: { sessionID },
});

const idle = (sessionID) => ({
  type: "session.idle",
  data: { sessionID },
});

const permissionAsked = (sessionID) => ({
  type: "permission.asked",
  data: { id: "per_1", sessionID, action: "edit" },
});

test("registers the auto-continue commands", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());

  assert.ok(harness.commands.get("auto-continue-enable"));
  assert.ok(harness.commands.get("auto-continue-disable"));
  assert.ok(harness.commands.get("auto-continue-infinite"));
  await cleanup();
  harness.restore();
});

test("continues after success in infinite mode with an improvement-focused message", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_infinite");

  harness.emit(succeeded("ses_infinite"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  const [call] = harness.syntheticCalls;
  assert.equal(call.sessionID, "ses_infinite");
  assert.notEqual(call.text, "continue");
  assert.match(call.text, /always something to improve/i);
  assert.match(call.text, /user's goal/i);
  assert.match(call.text, /user's request/i);
  assert.match(call.text, /AGENTS\.md/);
  assert.match(call.text, /best practices/i);
  assert.match(call.text, /common sense/i);
  assert.deepEqual(call.metadata, { source: "functora-opencode" });
  assert.deepEqual(harness.requests, []);
  await cleanup();
  harness.restore();
});

test("keeps continuing across repeated successes in infinite mode", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_infinite_loop");

  harness.emit(succeeded("ses_infinite_loop"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  for (const expected of [2, 3]) {
    harness.emit(started("ses_infinite_loop"));
    harness.emit(succeeded("ses_infinite_loop"));
    await waitUntil(() => harness.syntheticCalls.length >= expected);
  }

  assert.equal(harness.syntheticCalls.length, 3);
  assert.ok(
    harness.syntheticCalls.every(({ text }) => text !== "continue"),
  );
  assert.deepEqual(harness.requests, []);
  await cleanup();
  harness.restore();
});

test("uses the regular continuation message for failures in infinite mode", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_infinite_failure");

  harness.emit(failed("ses_infinite_failure"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.deepEqual(
    harness.syntheticCalls.map(({ text }) => text),
    ["continue"],
  );
  await cleanup();
  harness.restore();
});

test("switches from infinite mode back to enabled mode after success", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_switch_mode");

  harness.emit(succeeded("ses_switch_mode"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(started("ses_switch_mode"));
  await executeEnableCommand(harness, "ses_switch_mode");
  harness.emit(succeeded("ses_switch_mode"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.equal(harness.syntheticCalls.length, 1);
  assert.notEqual(harness.syntheticCalls[0].text, "continue");
  assert.match(harness.requests[0].body, /Finished\./);
  await cleanup();
  harness.restore();
});

test("switches from enabled mode to infinite mode", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_enable_infinite");

  harness.emit(succeeded("ses_enable_infinite"));
  await waitUntil(() => harness.requests.length >= 1);
  assert.deepEqual(harness.syntheticCalls, []);

  await executeInfiniteCommand(harness, "ses_enable_infinite");
  harness.emit(succeeded("ses_enable_infinite"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.notEqual(harness.syntheticCalls[0].text, "continue");
  await cleanup();
  harness.restore();
});

test("cancels a pending infinite continuation when switching to enabled", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, {
    ...config(),
    autoContinue: {
      retry: { initialDelayMs: 50, factor: 2, maxDelayMs: 100 },
    },
  });
  await executeInfiniteCommand(harness, "ses_cancel_infinite");

  harness.emit(succeeded("ses_cancel_infinite"));
  await waitUntil(() => harness.sessionGets >= 1);
  await new Promise((resolve) => setTimeout(resolve, 5));
  await executeEnableCommand(harness, "ses_cancel_infinite");
  await new Promise((resolve) => setTimeout(resolve, 80));

  assert.deepEqual(harness.syntheticCalls, []);
  await cleanup();
  harness.restore();
});

test("stops an infinite session when disabled", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_disable_infinite");

  harness.emit(succeeded("ses_disable_infinite"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(started("ses_disable_infinite"));
  await executeDisableCommand(harness, "ses_disable_infinite");
  harness.emit(succeeded("ses_disable_infinite"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.equal(harness.syntheticCalls.length, 1);
  await cleanup();
  harness.restore();
});

test("waits for required user input in infinite mode", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_infinite_input");

  harness.emit(permissionAsked("ses_infinite_input"));
  await waitUntil(() => harness.requests.length >= 1);
  harness.emit(succeeded("ses_infinite_input"));
  await new Promise((resolve) => setTimeout(resolve, 20));
  assert.deepEqual(harness.syntheticCalls, []);

  harness.emit({
    type: "permission.replied",
    data: { requestID: "per_1", sessionID: "ses_infinite_input" },
  });
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.notEqual(harness.syntheticCalls[0].text, "continue");
  assert.match(harness.syntheticCalls[0].text, /always something to improve/i);
  await cleanup();
  harness.restore();
});

test("retries the infinite continuation with the improvement message", async () => {
  const harness = createHarness({ failSynthetic: 1 });
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeInfiniteCommand(harness, "ses_infinite_retry");

  harness.emit(succeeded("ses_infinite_retry"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.equal(harness.syntheticCalls.length, 2);
  assert.ok(
    harness.syntheticCalls.every(({ text }) => text !== "continue"),
  );
  assert.equal(
    harness.syntheticCalls[0].text,
    harness.syntheticCalls[1].text,
  );
  await cleanup();
  harness.restore();
});

test("falls back after failures in infinite mode", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST], afterDelayMs: 8 },
      { initialDelayMs: 5, factor: 2, maxDelayMs: 100 },
    ),
  );
  await executeInfiniteCommand(harness, "ses_infinite_fallback");

  harness.emit(failed("ses_infinite_fallback"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(started("ses_infinite_fallback"));
  harness.emit(failed("ses_infinite_fallback"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.deepEqual(harness.switchModelCalls, [
    { sessionID: "ses_infinite_fallback", model: FIRST },
  ]);
  assert.deepEqual(
    harness.syntheticCalls.map(({ text }) => text),
    ["continue", "continue"],
  );
  await cleanup();
  harness.restore();
});

test("continues by default", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());

  harness.emit(failed("ses_default"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.deepEqual(harness.syntheticCalls, [
    {
      sessionID: "ses_default",
      text: "continue",
      metadata: { source: "functora-opencode" },
    },
  ]);
  await cleanup();
  harness.restore();
});

test("continues an enabled session exactly once", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_enabled");

  harness.emit(failed("ses_enabled"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.deepEqual(harness.syntheticCalls, [
    {
      sessionID: "ses_enabled",
      text: "continue",
      metadata: { source: "functora-opencode" },
    },
  ]);
  await cleanup();
  harness.restore();
});

test("continues again after continued executions fail", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_repeated");

  harness.emit(failed("ses_repeated"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  for (const expected of [2, 3]) {
    harness.emit({
      type: "session.execution.started",
      data: { sessionID: "ses_repeated" },
    });
    harness.emit(failed("ses_repeated"));
    await waitUntil(() => harness.syntheticCalls.length >= expected);
  }

  assert.deepEqual(
    harness.syntheticCalls.map(({ sessionID, text }) => ({ sessionID, text })),
    [
      { sessionID: "ses_repeated", text: "continue" },
      { sessionID: "ses_repeated", text: "continue" },
      { sessionID: "ses_repeated", text: "continue" },
    ],
  );
  assert.deepEqual(harness.requests, []);
  await cleanup();
  harness.restore();
});

test("does not continue after disabling a session", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_disabled");
  await executeDisableCommand(harness, "ses_disabled");

  harness.emit(failed("ses_disabled"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.deepEqual(harness.syntheticCalls, []);
  await cleanup();
  harness.restore();
});

test("tracks the mode independently per session", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_enabled");
  await executeDisableCommand(harness, "ses_disabled");

  harness.emit(failed("ses_enabled"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(failed("ses_disabled"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.deepEqual(
    harness.syntheticCalls.map(({ sessionID }) => sessionID),
    ["ses_enabled"],
  );
  await cleanup();
  harness.restore();
});

test("clears the mode when a session is deleted", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_deleted");

  harness.emit({
    type: "session.deleted",
    data: { sessionID: "ses_deleted" },
  });
  harness.emit(failed("ses_deleted"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.deepEqual(harness.syntheticCalls, []);
  await cleanup();
  harness.restore();
});

test("commands do not fail when called", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());

  await executeEnableCommand(harness, "ses_valid");
  await executeDisableCommand(harness, "ses_valid");

  await cleanup();
  harness.restore();
});

test("does not notify while the task auto continues", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_auto");

  harness.emit(failed("ses_auto"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  await waitUntil(() => harness.requests.length >= 0);

  assert.deepEqual(harness.requests, []);
  await cleanup();
  harness.restore();
});

test("notifies when the task finishes", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_done");

  harness.emit(succeeded("ses_done"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.match(harness.requests[0].body, /Finished\./);
  await cleanup();
  harness.restore();
});

test("does not notify twice when the task finishes and goes idle", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());

  harness.emit(succeeded("ses_once"));
  await waitUntil(() => harness.requests.length >= 1);
  harness.emit(idle("ses_once"));
  await waitUntil(() => harness.requests.length >= 1);
  await new Promise((resolve) => setTimeout(resolve, 20));

  assert.equal(harness.requests.length, 1);
  await cleanup();
  harness.restore();
});

test("notifies when the task waits for user input", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_input");

  harness.emit(permissionAsked("ses_input"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.match(harness.requests[0].body, /edit/);
  await cleanup();
  harness.restore();
});

test("notifies a failure that will not be continued", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeDisableCommand(harness, "ses_failed");

  harness.emit(failed("ses_failed"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.match(harness.requests[0].body, /boom/);
  await cleanup();
  harness.restore();
});

test("retries the continuation when the message cannot be sent", async () => {
  const harness = createHarness({ failSynthetic: 1 });
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_retry");

  harness.emit(failed("ses_retry"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.equal(harness.syntheticCalls.length, 2);
  assert.deepEqual(
    harness.syntheticCalls.map(({ text }) => text),
    ["continue", "continue"],
  );
  await cleanup();
  harness.restore();
});

test("backs off exponentially between retries", async () => {
  const harness = createHarness({ failSynthetic: 3 });
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_backoff");
  const messages = [];
  const originalError = console.error;
  console.error = (...args) => messages.push(args.join(" "));

  harness.emit(failed("ses_backoff"));
  await waitUntil(() => harness.syntheticCalls.length >= 4);
  console.error = originalError;

  assert.deepEqual(
    messages
      .map((message) => /retrying in (\d+)ms/.exec(message)?.[1])
      .filter((delay) => delay !== undefined),
    ["5", "10", "20"],
  );
  await cleanup();
  harness.restore();
});

test("backs off exponentially between automatic continuations", async () => {
  const harness = createHarness();
  const originalSynthetic = harness.ctx.session.synthetic;
  const syntheticTimes = [];
  harness.ctx.session.synthetic = async (input) => {
    syntheticTimes.push(Date.now());
    return originalSynthetic(input);
  };
  const cleanup = await setupFunctoraOpencode(harness.ctx, {
    ...config(),
    autoContinue: {
      retry: { initialDelayMs: 20, factor: 2, maxDelayMs: 80 },
    },
  });
  await executeEnableCommand(harness, "ses_provider_backoff");

  harness.emit(failed("ses_provider_backoff"));
  await waitUntil(() => syntheticTimes.length >= 1);
  for (const expected of [2, 3]) {
    harness.emit(started("ses_provider_backoff"));
    harness.emit(failed("ses_provider_backoff"));
    await waitUntil(() => syntheticTimes.length >= expected);
  }

  const gaps = syntheticTimes
    .slice(1)
    .map((time, index) => time - syntheticTimes[index]);
  assert.ok(gaps[0] >= 35, `expected a 40ms backoff, got ${gaps[0]}ms`);
  assert.ok(gaps[1] >= 75, `expected an 80ms backoff, got ${gaps[1]}ms`);
  await cleanup();
  harness.restore();
});

test("resets the continuation backoff after a successful execution", async () => {
  const harness = createHarness();
  const originalSynthetic = harness.ctx.session.synthetic;
  const syntheticTimes = [];
  harness.ctx.session.synthetic = async (input) => {
    syntheticTimes.push(Date.now());
    return originalSynthetic(input);
  };
  const cleanup = await setupFunctoraOpencode(harness.ctx, {
    ...config(),
    autoContinue: {
      retry: { initialDelayMs: 30, factor: 5, maxDelayMs: 500 },
    },
  });
  await executeEnableCommand(harness, "ses_healed");

  harness.emit(failed("ses_healed"));
  await waitUntil(() => syntheticTimes.length >= 1);
  harness.emit(started("ses_healed"));
  harness.emit(failed("ses_healed"));
  await waitUntil(() => syntheticTimes.length >= 2);

  harness.emit(started("ses_healed"));
  harness.emit(succeeded("ses_healed"));
  await new Promise((resolve) => setTimeout(resolve, 10));
  harness.emit(failed("ses_healed"));
  await waitUntil(() => syntheticTimes.length >= 3);

  const healedGap = syntheticTimes[2] - syntheticTimes[1];
  assert.ok(
    healedGap < 120,
    `expected the backoff to reset, got ${healedGap}ms`,
  );
  await cleanup();
  harness.restore();
});

test("notifies when the task idles after the continuation was disabled", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_disabled_idle");

  harness.emit(failed("ses_disabled_idle"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  await executeDisableCommand(harness, "ses_disabled_idle");
  harness.emit(idle("ses_disabled_idle"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.equal(harness.requests.length, 1);
  await cleanup();
  harness.restore();
});

test("stops retrying when auto continuation is disabled", async () => {
  const harness = createHarness({ failSynthetic: 1 });
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_stop");

  harness.emit(failed("ses_stop"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  await executeDisableCommand(harness, "ses_stop");
  await new Promise((resolve) => setTimeout(resolve, 50));

  assert.equal(harness.syntheticCalls.length, 1);
  await cleanup();
  harness.restore();
});

test("does not retry after the session was deleted", async () => {
  const harness = createHarness({ failSynthetic: 1 });
  const cleanup = await setupFunctoraOpencode(harness.ctx, config());
  await executeEnableCommand(harness, "ses_gone");

  harness.emit(failed("ses_gone"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit({
    type: "session.deleted",
    data: { sessionID: "ses_gone" },
  });
  await new Promise((resolve) => setTimeout(resolve, 50));

  assert.equal(harness.syntheticCalls.length, 1);
  await cleanup();
  harness.restore();
});

test("registers fallback hooks only when fallback models are configured", async () => {
  const plain = createHarness();
  const cleanupPlain = await setupFunctoraOpencode(plain.ctx, config());
  assert.deepEqual([...plain.hooks.keys()], []);
  await cleanupPlain();
  plain.restore();

  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 30 }),
  );
  assert.deepEqual([...harness.hooks.keys()].sort(), [
    "model.request",
    "prompt",
    "retry",
  ]);
  await cleanup();
  assert.deepEqual([...harness.hooks.keys()], []);
  assert.equal(harness.disposedHooks.length, 3);
  harness.restore();
});

test("suppresses native retries only for enabled primary requests", async () => {
  const harness = createHarness();
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 30 }),
  );
  const onModelRequest = harness.hooks.get("model.request");
  const onRetry = harness.hooks.get("retry");
  const retryEvent = (decision = { retry: true, delay: 1000 }) => ({
    sessionID: "ses_hook",
    agent: "build",
    model: PRIMARY,
    error: { message: "boom" },
    attempt: 1,
    decision,
  });

  await onModelRequest({
    sessionID: "ses_hook",
    agent: "build",
    model: PRIMARY,
    kind: "compaction",
  });
  const compaction = retryEvent();
  await onRetry(compaction);
  assert.deepEqual(compaction.decision, { retry: true, delay: 1000 });

  await onModelRequest({
    sessionID: "ses_hook",
    agent: "build",
    model: PRIMARY,
    kind: "primary",
  });
  await onModelRequest({
    sessionID: "ses_hook",
    agent: "title",
    model: PRIMARY,
    kind: "title",
  });
  const primary = retryEvent();
  await onRetry(primary);
  assert.deepEqual(primary.decision, { retry: false });

  await onModelRequest({
    sessionID: "ses_hook",
    agent: "build",
    model: PRIMARY,
    kind: "compaction",
  });
  const laterCompaction = retryEvent();
  await onRetry(laterCompaction);
  assert.deepEqual(laterCompaction.decision, { retry: true, delay: 1000 });

  await onModelRequest({
    sessionID: "ses_hook",
    agent: "build",
    model: PRIMARY,
    kind: "primary",
  });
  await executeDisableCommand(harness, "ses_hook");
  const disabled = retryEvent();
  await onRetry(disabled);
  assert.deepEqual(disabled.decision, { retry: true, delay: 1000 });

  await cleanup();
  harness.restore();
});

test("auto-continues the primary model then falls back at the threshold", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST, SECOND], afterDelayMs: 8 },
      { initialDelayMs: 5, factor: 2, maxDelayMs: 100 },
    ),
  );
  const syntheticModels = [];
  const originalSynthetic = harness.ctx.session.synthetic;
  harness.ctx.session.synthetic = async (input) => {
    syntheticModels.push(harness.model);
    return originalSynthetic(input);
  };

  harness.emit(failed("ses_ladder"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  assert.equal(harness.switchModelCalls.length, 0);
  assert.deepEqual(syntheticModels[0], PRIMARY);

  harness.emit(started("ses_ladder"));
  harness.emit(failed("ses_ladder"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.equal(harness.switchModelCalls.length, 1);
  assert.deepEqual(harness.switchModelCalls[0], {
    sessionID: "ses_ladder",
    model: FIRST,
  });
  assert.deepEqual(syntheticModels[1], FIRST);
  await cleanup();
  harness.restore();
});

test("preserves the pending fallback when synthetic delivery fails", async () => {
  const harness = createHarness({ model: PRIMARY, failSynthetic: 1 });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 5 }),
  );

  harness.emit(failed("ses_delivery"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.deepEqual(harness.switchModelCalls, [
    { sessionID: "ses_delivery", model: FIRST },
  ]);
  assert.deepEqual(
    harness.syntheticCalls.map(({ text }) => text),
    ["continue", "continue"],
  );
  await cleanup();
  harness.restore();
});

test("retries the model switch before sending the fallback continuation", async () => {
  const harness = createHarness({ model: PRIMARY, failSwitchModel: 1 });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 5 }),
  );

  harness.emit(failed("ses_switch"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.equal(harness.switchModelCalls.length, 2);
  assert.deepEqual(harness.switchModelCalls[1], {
    sessionID: "ses_switch",
    model: FIRST,
  });
  assert.equal(harness.model.providerID, "backup");
  await cleanup();
  harness.restore();
});

test("preserves the fallback model after a successful execution", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST], afterDelayMs: 8 },
      { initialDelayMs: 5, factor: 2, maxDelayMs: 100 },
    ),
  );

  harness.emit(failed("ses_restore"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(started("ses_restore"));
  harness.emit(failed("ses_restore"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);
  assert.deepEqual(harness.switchModelCalls[0], {
    sessionID: "ses_restore",
    model: FIRST,
  });

  await new Promise((resolve) => setTimeout(resolve, 30));
  harness.emit(started("ses_restore"));
  harness.emit(succeeded("ses_restore"));
  await new Promise((resolve) => setTimeout(resolve, 20));

  assert.equal(harness.switchModelCalls.length, 1);
  assert.deepEqual(harness.model, FIRST);
  await cleanup();
  harness.restore();
});

test("preserves the fallback model before a new prompt", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 1 }),
  );

  harness.emit(failed("ses_prompt"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  assert.equal(harness.model.providerID, "backup");

  await new Promise((resolve) => setTimeout(resolve, 15));
  const onPrompt = harness.hooks.get("prompt");
  await onPrompt({ sessionID: "ses_prompt", messageID: "msg_1" });
  assert.equal(harness.switchModelCalls.length, 1);
  assert.equal(harness.model.providerID, "backup");
  await cleanup();
  harness.restore();
});

test("tracks model changes from session step events", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 1 }),
  );

  harness.emit(stepStarted("ses_step", SECOND));
  harness.emit(failed("ses_step"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);

  assert.deepEqual(harness.switchModelCalls, [
    { sessionID: "ses_step", model: FIRST },
  ]);
  await cleanup();
  harness.restore();
});

test("does not fall back for a disabled session", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 1 }),
  );
  await executeDisableCommand(harness, "ses_disabled_fallback");

  harness.emit(failed("ses_disabled_fallback"));
  await waitUntil(() => harness.requests.length >= 1);

  assert.deepEqual(harness.syntheticCalls, []);
  assert.deepEqual(harness.switchModelCalls, []);
  await cleanup();
  harness.restore();
});

test("keeps the existing backoff behavior with empty fallback models", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [], afterDelayMs: 1 }),
  );
  assert.deepEqual([...harness.hooks.keys()], []);
  await executeEnableCommand(harness, "ses_empty_fallback");

  harness.emit(failed("ses_empty_fallback"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  harness.emit(started("ses_empty_fallback"));
  harness.emit(failed("ses_empty_fallback"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);

  assert.deepEqual(harness.switchModelCalls, []);
  assert.deepEqual(
    harness.syntheticCalls.map(({ text }) => text),
    ["continue", "continue"],
  );
  await cleanup();
  harness.restore();
});

test("does not override an external model change before a prompt", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 5 }),
  );

  harness.emit(failed("ses_external"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  assert.deepEqual(harness.switchModelCalls, [
    { sessionID: "ses_external", model: FIRST },
  ]);

  harness.setModel(SECOND);
  await harness.hooks.get("prompt")({
    sessionID: "ses_external",
    messageID: "msg_external",
  });
  assert.equal(harness.switchModelCalls.length, 1);

  harness.emit(started("ses_external"));
  harness.emit(failed("ses_external"));
  await waitUntil(() => harness.switchModelCalls.length >= 2);
  assert.deepEqual(harness.switchModelCalls[1], {
    sessionID: "ses_external",
    model: FIRST,
  });
  await cleanup();
  harness.restore();
});

test("resets the ladder when the session model is selected externally", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST], afterDelayMs: 50 },
      { initialDelayMs: 25, factor: 2, maxDelayMs: 100 },
    ),
  );
  const syntheticModels = [];
  const originalSynthetic = harness.ctx.session.synthetic;
  harness.ctx.session.synthetic = async (input) => {
    syntheticModels.push(harness.model);
    return originalSynthetic(input);
  };

  harness.emit(failed("ses_selected"));
  await waitUntil(() => harness.sessionGets >= 1);
  harness.setModel(SECOND);
  harness.emit({
    type: "session.model.selected",
    data: { sessionID: "ses_selected", model: SECOND },
  });
  await waitUntil(() => harness.sessionGets >= 2);

  await waitUntil(() => harness.syntheticCalls.length >= 1);
  assert.deepEqual(harness.switchModelCalls, []);
  assert.deepEqual(syntheticModels, [SECOND]);

  harness.emit(started("ses_selected"));
  harness.emit(failed("ses_selected"));
  await waitUntil(() => harness.syntheticCalls.length >= 2);
  assert.deepEqual(harness.switchModelCalls, []);
  assert.deepEqual(syntheticModels, [SECOND, SECOND]);
  await cleanup();
  harness.restore();
});

test("promotes an expired higher-priority model across default variants", async () => {
  const harness = createHarness({
    model: { ...PRIMARY, variant: "default" },
  });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig({ models: [FIRST], afterDelayMs: 5 }),
  );

  harness.emit(failed("ses_variant"));
  await waitUntil(() => harness.syntheticCalls.length >= 1);
  assert.deepEqual(harness.switchModelCalls, [
    { sessionID: "ses_variant", model: FIRST },
  ]);

  await new Promise((resolve) => setTimeout(resolve, 15));
  harness.emit(started("ses_variant"));
  harness.emit(stepStarted("ses_variant", { ...FIRST, variant: "default" }));
  harness.emit(failed("ses_variant"));
  await waitUntil(() => harness.switchModelCalls.length >= 2);

  assert.deepEqual(harness.switchModelCalls[1], {
    sessionID: "ses_variant",
    model: PRIMARY,
  });
  await cleanup();
  harness.restore();
});

test("cancels a pending recovery timer when disabled", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST], afterDelayMs: 50 },
      { initialDelayMs: 25, factor: 2, maxDelayMs: 100 },
    ),
  );

  harness.emit(failed("ses_cancel_disable"));
  await waitUntil(() => harness.sessionGets >= 1);
  await new Promise((resolve) => setTimeout(resolve, 2));
  await executeDisableCommand(harness, "ses_cancel_disable");
  await new Promise((resolve) => setTimeout(resolve, 50));

  assert.deepEqual(harness.syntheticCalls, []);
  assert.deepEqual(harness.switchModelCalls, []);
  await cleanup();
  harness.restore();
});

test("cancels a pending recovery timer when the session is deleted", async () => {
  const harness = createHarness({ model: PRIMARY });
  const cleanup = await setupFunctoraOpencode(
    harness.ctx,
    fallbackConfig(
      { models: [FIRST], afterDelayMs: 50 },
      { initialDelayMs: 25, factor: 2, maxDelayMs: 100 },
    ),
  );

  harness.emit(failed("ses_cancel_deleted"));
  await waitUntil(() => harness.sessionGets >= 1);
  harness.emit({
    type: "session.deleted",
    data: { sessionID: "ses_cancel_deleted" },
  });
  await new Promise((resolve) => setTimeout(resolve, 50));

  assert.deepEqual(harness.syntheticCalls, []);
  assert.deepEqual(harness.switchModelCalls, []);
  await cleanup();
  harness.restore();
});
