import assert from "node:assert/strict";
import { test } from "node:test";
import { clampZoom, stepZoom, ZOOM_MAX, ZOOM_MIN, zoomAction } from "./zoom.ts";

const base = {
  metaKey: false,
  ctrlKey: false,
  altKey: false,
  shiftKey: false,
  repeat: false,
};

test("zoom steps move one level at a time", () => {
  assert.equal(stepZoom(1, 1), 1.1);
  assert.equal(stepZoom(1, -1), 0.9);
  assert.equal(stepZoom(0.67, -1), 0.5);
  assert.equal(stepZoom(ZOOM_MAX, 1), ZOOM_MAX);
  assert.equal(stepZoom(ZOOM_MIN, -1), ZOOM_MIN);
});

test("non-step levels move to the neighbouring step", () => {
  assert.equal(stepZoom(1.37, 1), 1.5);
  assert.equal(stepZoom(1.37, -1), 1.25);
});

test("clamping keeps the level inside the accepted range", () => {
  assert.equal(clampZoom(4), ZOOM_MAX);
  assert.equal(clampZoom(0.1), ZOOM_MIN);
  assert.equal(clampZoom(undefined), 1);
  assert.equal(clampZoom(Number.NaN), 1);
  assert.equal(clampZoom(1.1), 1.1);
});

test("Command gestures zoom on macOS", () => {
  assert.equal(zoomAction({ ...base, code: "Equal", metaKey: true }, true), "in");
  assert.equal(zoomAction({ ...base, code: "Equal", metaKey: true, shiftKey: true }, true), "in");
  assert.equal(zoomAction({ ...base, code: "Minus", metaKey: true }, true), "out");
  assert.equal(zoomAction({ ...base, code: "Digit0", metaKey: true }, true), "reset");
  assert.equal(zoomAction({ ...base, code: "Equal", ctrlKey: true }, true), null);
});

test("Control gestures zoom elsewhere", () => {
  assert.equal(zoomAction({ ...base, code: "Equal", ctrlKey: true }, false), "in");
  assert.equal(zoomAction({ ...base, code: "Minus", ctrlKey: true }, false), "out");
  assert.equal(zoomAction({ ...base, code: "Digit0", ctrlKey: true }, false), "reset");
  assert.equal(zoomAction({ ...base, code: "Equal", metaKey: true }, false), null);
});

test("numeric keypad works and other gestures stay unclaimed", () => {
  assert.equal(zoomAction({ ...base, code: "NumpadAdd", ctrlKey: true }, false), "in");
  assert.equal(zoomAction({ ...base, code: "NumpadSubtract", ctrlKey: true }, false), "out");
  assert.equal(zoomAction({ ...base, code: "Numpad0", ctrlKey: true }, false), "reset");
  assert.equal(zoomAction({ ...base, code: "Digit0", ctrlKey: true, shiftKey: true }, false), null);
  assert.equal(zoomAction({ ...base, code: "Equal", ctrlKey: true, altKey: true }, false), null);
  assert.equal(zoomAction({ ...base, code: "Equal", ctrlKey: true, repeat: true }, false), null);
  assert.equal(zoomAction({ ...base, code: "Equal", ctrlKey: true, isComposing: true }, false), null);
  assert.equal(zoomAction({ ...base, code: "KeyE", ctrlKey: true }, false), null);
  assert.equal(zoomAction({ ...base, code: "Equal" }, false), null);
});
