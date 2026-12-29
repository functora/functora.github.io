import assert from "node:assert/strict";
import test from "node:test";

import { notificationFor } from "../dist/notification.js";

const decide = (request) =>
  notificationFor({
    kind: "finished",
    mode: "enabled",
    action: "stop",
    continuing: false,
    notified: new Set(),
    notifiedInputs: new Set(),
    inputKey: "",
    ...request,
  });

test("notifies when the task finishes", () => {
  assert.equal(decide({ kind: "finished" }), "finished");
});

test("suppresses the finished notification in infinite mode", () => {
  assert.equal(
    decide({ kind: "finished", mode: "infinite", action: "continue" }),
    undefined,
  );
});

test("suppresses a failure notification in infinite mode while continuing", () => {
  assert.equal(
    decide({ kind: "failed", mode: "infinite", action: "continue" }),
    undefined,
  );
  assert.equal(
    decide({ kind: "failed", mode: "infinite", action: "wait" }),
    undefined,
  );
});

test("does not repeat a finished notification", () => {
  assert.equal(
    decide({ kind: "finished", notified: new Set(["finished"]) }),
    undefined,
  );
});

test("notifies a failure that will not be continued", () => {
  assert.equal(decide({ kind: "failed", action: "stop" }), "failed");
});

test("suppresses a failure that will be continued", () => {
  assert.equal(
    decide({ kind: "failed", action: "continue" }),
    undefined,
  );
});

test("suppresses a failure that waits for user input", () => {
  assert.equal(decide({ kind: "failed", action: "wait" }), undefined);
});

test("notifies a failure while auto continuation is disabled", () => {
  assert.equal(
    decide({ kind: "failed", mode: "disabled", action: "wait" }),
    "failed",
  );
});

test("does not repeat a failure notification", () => {
  assert.equal(
    decide({ kind: "failed", notified: new Set(["failed"]) }),
    undefined,
  );
});

test("notifies a permission request", () => {
  assert.equal(
    decide({ kind: "permission", inputKey: "permission:per_1" }),
    "permission",
  );
});

test("does not repeat a permission request", () => {
  assert.equal(
    decide({
      kind: "permission",
      inputKey: "permission:per_1",
      notifiedInputs: new Set(["permission:per_1"]),
    }),
    undefined,
  );
});

test("notifies a form request", () => {
  assert.equal(
    decide({ kind: "form", inputKey: "form:form_1" }),
    "form",
  );
});

test("notifies an interrupted execution", () => {
  assert.equal(decide({ kind: "interrupted" }), "interrupted");
});

test("suppresses an interruption while a continuation is pending", () => {
  assert.equal(
    decide({ kind: "interrupted", continuing: true }),
    undefined,
  );
});

test("notifies an idle session that waits for input", () => {
  assert.equal(decide({ kind: "idle" }), "idle");
});

test("suppresses an idle session while a continuation is pending", () => {
  assert.equal(decide({ kind: "idle", continuing: true }), undefined);
});

test("suppresses an idle session after the task was announced", () => {
  assert.equal(
    decide({ kind: "idle", notified: new Set(["finished"]) }),
    undefined,
  );
});
