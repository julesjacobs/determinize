// The worker's side of the playground protocol (version 1 of github.com/flgrubm/playgrounds'
// docs/protocol.md): JSON-RPC 2.0 messages as strings through postMessage, the open documents with
// full-text sync, cancellation, and `playground/items` for streamed items. The handlers are the
// server's (server.ts). This loop is written for the simulator, so that the bundle holds no code
// of the playgrounds repository.

/** An LSP position: a line and a UTF-16 column, both from 0. */
export interface Position {
  line: number;
  character: number;
}

export interface Range {
  start: Position;
  end: Position;
}

export interface Document {
  uri: string;
  version: number;
  text: string;
}

/** An output item (docs/protocol.md §5.3). */
export interface Item {
  kind: string;
  data: unknown;
  id?: string;
  op?: "append" | "replace" | "clear";
  actions?: { id: string; title: string; args?: unknown }[];
  source?: Range;
}

export type Trigger = "run" | "change" | "demand";

export interface Produced {
  status: "ok" | "error";
  items?: Item[];
}

export interface ProduceContext {
  document: Document;
  trigger: Trigger;
  /** Streams items before the answer, as `playground/items`. */
  emit(items: Item[]): void;
  /** Aborted when the host cancels the request. */
  signal: AbortSignal;
}

export interface ActionContext extends Omit<ProduceContext, "trigger"> {
  item: string;
  action: string;
  args: unknown;
}

export interface Handlers {
  /** The `initialize` result's capabilities. */
  capabilities: Record<string, unknown>;
  serverInfo: { name: string; version: string };
  diagnose(document: Document): unknown[];
  /** LSP requests on a document, by method; `params` are the request's. */
  requests: Record<string, (document: Document, params: Record<string, unknown>) => unknown>;
  produce: Record<string, (context: ProduceContext) => Produced | Promise<Produced>>;
  action(context: ActionContext): Produced | Promise<Produced>;
}

const codes = {
  invalidParams: -32602,
  methodNotFound: -32601,
  internalError: -32603,
  serverNotInitialized: -32002,
  requestCancelled: -32800,
};

class RpcError extends Error {
  declare code: number;
  constructor(code: number, message: string) {
    super(message);
    this.code = code;
  }
}

/** Thrown out of `emit` once the request is cancelled, which ends a handler that streams. */
class Cancelled extends Error {}

interface Message {
  id?: number | string;
  method?: string;
  params?: Record<string, unknown>;
}

/** Serves `handlers` on `post` and the messages given to the returned function. */
export function serve(handlers: Handlers, post: (message: string) => void) {
  const documents = new Map<string, Document>();
  const running = new Map<number | string, AbortController>();
  let initialized = false;
  const send = (message: object) => post(JSON.stringify({ jsonrpc: "2.0", ...message }));

  const publish = (document: Document) => {
    let diagnostics: unknown[];
    try {
      diagnostics = handlers.diagnose(document);
    } catch {
      diagnostics = [];
    }
    send({
      method: "textDocument/publishDiagnostics",
      params: { uri: document.uri, version: document.version, diagnostics },
    });
  };

  const documentOf = (params: Record<string, unknown> | undefined) => {
    const uri = (params?.textDocument as { uri?: unknown } | undefined)?.uri;
    const document = typeof uri === "string" ? documents.get(uri) : undefined;
    if (!document) throw new RpcError(codes.invalidParams, `no open document ${String(uri)}`);
    return document;
  };

  const emitter = (id: number | string, signal: AbortSignal) => (items: Item[]) => {
    if (signal.aborted) throw new Cancelled();
    send({ method: "playground/items", params: { request: id, items } });
  };

  async function request(message: Required<Message>, signal: AbortSignal): Promise<unknown> {
    const { method, params, id } = message;
    if (method === "initialize") {
      initialized = true;
      return { capabilities: handlers.capabilities, serverInfo: handlers.serverInfo };
    }
    if (!initialized) throw new RpcError(codes.serverNotInitialized, "not initialized");
    if (method === "shutdown") return null;
    if (method === "playground/reset") return null;
    if (method === "playground/produce") {
      const output = String(params.output);
      const produce = handlers.produce[output];
      if (!produce) throw new RpcError(codes.invalidParams, `no output ${output}`);
      const trigger = (params.trigger as Trigger | undefined) ?? "run";
      return produce({ document: documentOf(params), trigger, emit: emitter(id, signal), signal });
    }
    if (method === "playground/action") {
      return handlers.action({
        document: documentOf(params),
        item: String(params.item),
        action: String(params.action),
        args: params.args,
        emit: emitter(id, signal),
        signal,
      });
    }
    const handler = handlers.requests[method];
    if (!handler) throw new RpcError(codes.methodNotFound, `unknown method ${method}`);
    return handler(documentOf(params), params);
  }

  function notification(method: string, params: Record<string, unknown> = {}) {
    const textDocument = params.textDocument as Partial<Document> | undefined;
    switch (method) {
      case "textDocument/didOpen": {
        if (!textDocument?.uri) return;
        const document = {
          uri: textDocument.uri,
          version: textDocument.version ?? 0,
          text: textDocument.text ?? "",
        };
        documents.set(document.uri, document);
        publish(document);
        return;
      }
      case "textDocument/didChange": {
        const old = textDocument?.uri ? documents.get(textDocument.uri) : undefined;
        const changes = params.contentChanges as { text: string }[] | undefined;
        const text = changes?.at(-1)?.text;
        if (!old || text === undefined) return;
        const document = { ...old, version: textDocument?.version ?? old.version + 1, text };
        documents.set(old.uri, document);
        publish(document);
        return;
      }
      case "textDocument/didClose":
        if (textDocument?.uri) documents.delete(textDocument.uri);
        return;
      case "$/cancelRequest":
        running.get(params.id as number | string)?.abort();
        return;
      case "exit":
        (globalThis as { close?: () => void }).close?.();
        return;
    }
  }

  return (text: string) => {
    let message: Message;
    try {
      message = JSON.parse(text);
    } catch {
      return;
    }
    if (typeof message?.method !== "string") return;
    if (message.id === undefined) {
      notification(message.method, message.params);
      return;
    }
    const { id } = message;
    const controller = new AbortController();
    running.set(id, controller);
    const answer = (result: unknown) =>
      controller.signal.aborted
        ? send({ id, error: { code: codes.requestCancelled, message: "cancelled" } })
        : send({ id, result: result ?? null });
    const fail = (error: unknown) => {
      if (controller.signal.aborted || error instanceof Cancelled) {
        send({ id, error: { code: codes.requestCancelled, message: "cancelled" } });
      } else {
        const code = error instanceof RpcError ? error.code : codes.internalError;
        send({
          id,
          error: { code, message: error instanceof Error ? error.message : String(error) },
        });
      }
    };
    Promise.resolve()
      .then(() =>
        request(
          { id, method: message.method as string, params: message.params ?? {} },
          controller.signal,
        ),
      )
      .then(answer, fail)
      .finally(() => running.delete(id));
  };
}
