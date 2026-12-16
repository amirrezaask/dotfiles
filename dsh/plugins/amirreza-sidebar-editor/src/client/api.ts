/** The authenticated browser client for the editor's Host route. */

/** The pre-boot Fetch carrier the Desktop shell installs for page-owned requests. */
interface FetchHook {
  fetch(input: string, init?: RequestInit): Promise<Response>;
}

const ROUTE = "api/amirreza-sidebar-editor";

/** A Host failure with its stable code. */
export class HostError extends Error {
  readonly code: string;

  constructor(code: string, message: string) {
    super(message);
    this.name = "HostError";
    this.code = code;
  }
}

/** The envelope every route answer uses. */
type Answer<T> =
  | { readonly ok: true; readonly value: T }
  | { readonly ok: false; readonly error: { readonly code: string; readonly message: string } };

/** Post one operation to the Host. */
export async function hostRequest<T>(body: Record<string, unknown>, signal?: AbortSignal): Promise<T> {
  const hook = (globalThis as { __DSH_FILE_UPLOAD__?: FetchHook }).__DSH_FILE_UPLOAD__;
  const init: RequestInit = {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify(body),
    ...(signal === undefined ? {} : { signal }),
  };
  const response = hook === undefined
    ? await fetch(ROUTE, init)
    : await hook.fetch(ROUTE, init);
  if (!response.ok && response.status !== 200) {
    throw new HostError("http/" + String(response.status), await response.text());
  }
  const answer = (await response.json()) as Answer<T>;
  if (answer.ok) return answer.value;
  throw new HostError(answer.error.code, answer.error.message);
}