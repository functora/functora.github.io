import assert from "node:assert/strict";
import test from "node:test";

import {
  autoContinueModeOf,
  setAutoContinueMode,
} from "../dist/runtime.js";

test("defaults auto continuation to enabled", () => {
  assert.equal(autoContinueModeOf(new Map(), "ses_default"), "enabled");
});

test("tracks auto continuation independently per session", () => {
  const enabled = setAutoContinueMode(new Map(), "ses_enabled", "enabled");
  const disabled = setAutoContinueMode(enabled, "ses_enabled", "disabled");
  const infinite = setAutoContinueMode(disabled, "ses_enabled", "infinite");
  const backToEnabled = setAutoContinueMode(
    infinite,
    "ses_enabled",
    "enabled",
  );

  assert.equal(autoContinueModeOf(enabled, "ses_enabled"), "enabled");
  assert.equal(autoContinueModeOf(disabled, "ses_enabled"), "disabled");
  assert.equal(autoContinueModeOf(infinite, "ses_enabled"), "infinite");
  assert.equal(autoContinueModeOf(backToEnabled, "ses_enabled"), "enabled");
  assert.equal(autoContinueModeOf(new Map(), "missing_session"), "enabled");
});
