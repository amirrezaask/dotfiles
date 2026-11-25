/** Minimal JSON-RPC framing for a stdio language server. */

export type JsonRpcId = number | string;

export interface JsonRpcMessage {
  readonly jsonrpc: "2.0";
  readonly id?: JsonRpcId;
  readonly method?: string;
  readonly params?: unknown;
  readonly result?: unknown;
  readonly error?: { readonly code: number; readonly message: string; readonly data?: unknown };
}

/** Encode one message with the base protocol's Content-Length header. */
export function encodeMessage(message: JsonRpcMessage): string {
  const body = JSON.stringify(message);
  return `Content-Length: ${Buffer.byteLength(body, "utf8")}\r\n\r\n${body}`;
}

/**
 * Read every complete message in a buffer.
 * @returns the messages and the bytes that belong to an incomplete frame.
 */
export function decodeMessages(buffer: Buffer): { messages: JsonRpcMessage[]; rest: Buffer } {
  const messages: JsonRpcMessage[] = [];
  let offset = 0;
  while (true) {
    const headerEnd = buffer.indexOf("\r\n\r\n", offset);
    if (headerEnd < 0) break;
    const header = buffer.subarray(offset, headerEnd).toString("ascii");
    const match = /(?:^|\r\n)content-length:\s*(\d+)/i.exec(header);
    if (match === null) throw new Error("language server sent a frame without Content-Length");
    const length = Number(match[1]);
    const start = headerEnd + 4;
    if (buffer.length < start + length) break;
    const body = buffer.subarray(start, start + length).toString("utf8");
    messages.push(JSON.parse(body) as JsonRpcMessage);
    offset = start + length;
  }
  return { messages, rest: buffer.subarray(offset) };
}
