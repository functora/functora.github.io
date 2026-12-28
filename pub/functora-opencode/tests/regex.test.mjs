import assert from "node:assert/strict";
import test from "node:test";

import {
  createRecovery,
  normalizeFallbackConfig,
  parseRegexPattern,
} from "../dist/recovery.js";

test("parses regex pattern correctly", () => {
  assert.deepEqual(parseRegexPattern("/free/i"), { source: "free", flags: "i" });
});

test("rejects invalid regex patterns", () => {
  assert.equal(parseRegexPattern("/invalid"), undefined);
  assert.equal(parseRegexPattern("not-a-regex"), undefined);
  assert.equal(parseRegexPattern("/"), undefined);
});

test("normalizes fallback config preserving config order", () => {
  const result = normalizeFallbackConfig({
    models: [
      "/free/i",
      "opencode/deepseek-v4.1-flash-free",
      "opencode/deepseek-v4.1-flash-free",
    ],
    afterDelayMs: 60_000,
  });

  // Preserves config order: regex first, then exact ref (deduped).
  assert.deepEqual(result.models, [
    { source: "free", flags: "i" },
    { providerID: "opencode", id: "deepseek-v4.1-flash-free" },
  ]);
  assert.equal(result.afterDelayMs, 60_000);
});

test("normalizes fallback config with only regex entries", () => {
  const result = normalizeFallbackConfig({
    models: ["/free/i", "/open/i"],
    afterDelayMs: 30,
  });

  assert.deepEqual(result.models, [
    { source: "free", flags: "i" },
    { source: "open", flags: "i" },
  ]);
  assert.equal(result.afterDelayMs, 30);
});

test("normalizes fallback config with invalid regex patterns", () => {
  const result = normalizeFallbackConfig({
    models: ["/free/i", "/invalid", "/free/i"],
  });

  assert.deepEqual(result.models, [{ source: "free", flags: "i" }]);
});

test("creates recovery ladder expanding regex entries", () => {
  const available = [
    { providerID: "opencode", modelID: "deepseek-v4.1-flash-free", name: "DeepSeek Flash Free", variant: "fast" },
    { providerID: "kilo", modelID: "openrouter", name: "OpenRouter Free Models Router", variant: "default" },
    { providerID: "nvidia", modelID: "minimax-m3.1-flash", name: "MiniMax M3.1 Flash", variant: undefined },
  ];

  const config = normalizeFallbackConfig({ models: ["/free/i"], afterDelayMs: 60_000 });
  const state = createRecovery(
    { providerID: "opencode", id: "deepseek-v4" },
    config,
    available,
  );

  assert.deepEqual(state.ladder, [
    { providerID: "opencode", id: "deepseek-v4" },
    { providerID: "opencode", id: "deepseek-v4.1-flash-free", variant: "fast" },
    { providerID: "kilo", id: "openrouter" },
  ]);
});

test("empty available models leaves regex entries unexpanded", () => {
  const config = normalizeFallbackConfig({ models: ["/free/i"], afterDelayMs: 60_000 });
  const state = createRecovery(
    { providerID: "opencode", id: "deepseek-v4" },
    config,
  );

  assert.deepEqual(state.ladder, [
    { providerID: "opencode", id: "deepseek-v4" },
  ]);
});

test("regex matching is case-insensitive with the i flag", () => {
  const available = [
    { providerID: "opencode", modelID: "deepseek-v4.1-flash-free", name: "DeepSeek Flash Free", variant: undefined },
  ];

  const config = normalizeFallbackConfig({ models: ["/FREE/i"], afterDelayMs: 60_000 });
  const state = createRecovery(
    { providerID: "opencode", id: "deepseek-v4" },
    config,
    available,
  );

  assert.deepEqual(state.ladder, [
    { providerID: "opencode", id: "deepseek-v4" },
    { providerID: "opencode", id: "deepseek-v4.1-flash-free" },
  ]);
});

test("regex matching without the i flag is case-sensitive", () => {
  const available = [
    { providerID: "opencode", modelID: "deepseek-v4.1-flash-free", name: "DeepSeek Flash Free", variant: undefined },
  ];

  const config = normalizeFallbackConfig({ models: ["/FREE/"], afterDelayMs: 60_000 });
  const state = createRecovery(
    { providerID: "opencode", id: "deepseek-v4" },
    config,
    available,
  );

  // "FREE" does not match "free" case-sensitively.
  assert.deepEqual(state.ladder, [
    { providerID: "opencode", id: "deepseek-v4" },
  ]);
});

test("regex matches against model name only", () => {
  const available = [
    { providerID: "kilo", modelID: "openrouter", name: "OpenRouter Free Models Router", variant: undefined },
    { providerID: "nvidia", modelID: "minimax-m3.1-flash", name: "MiniMax M3.1 Flash", variant: undefined },
  ];

  const config = normalizeFallbackConfig({ models: ["/router/i"], afterDelayMs: 60_000 });
  const state = createRecovery(
    { providerID: "opencode", id: "deepseek-v4" },
    config,
    available,
  );

  // "router" matches "openrouter" (modelID) and "OpenRouter" (name), not MiniMax.
  assert.deepEqual(state.ladder, [
    { providerID: "opencode", id: "deepseek-v4" },
    { providerID: "kilo", id: "openrouter" },
  ]);
});
