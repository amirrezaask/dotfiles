import assert from "node:assert/strict";
import { test } from "node:test";
import { decodeMessages, encodeMessage } from "./host/jsonrpc.ts";

test("encodes a Content-Length frame", () => {
  const frame = encodeMessage({ jsonrpc: "2.0", id: 1, method: "initialize", params: {} });
  assert.match(frame, /^Content-Length: \d+\r\n\r\n/);
  assert.ok(frame.endsWith("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"));
});

test("decodes several frames and keeps a partial tail", () => {
  const one = encodeMessage({ jsonrpc: "2.0", id: 1, result: { ok: true } });
  const two = encodeMessage({ jsonrpc: "2.0", method: "window/logMessage", params: { message: "hi" } });
  const decoded = decodeMessages(Buffer.from(one + two + "Content-Length: 99\r\n\r\n{"));
  assert.equal(decoded.messages.length, 2);
  assert.deepEqual(decoded.messages[0], { jsonrpc: "2.0", id: 1, result: { ok: true } });
  assert.equal(decoded.rest.toString(), "Content-Length: 99\r\n\r\n{");
});

test("rejects a frame without Content-Length", () => {
  assert.throws(() => decodeMessages(Buffer.from("X-Test: 1\r\n\r\n{}")), /Content-Length/);
});
