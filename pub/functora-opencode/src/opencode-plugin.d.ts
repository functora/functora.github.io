declare module "@opencode/plugin" {
  type Cleanup = () => void | Promise<void>;

  export interface LocationInfo {
    readonly directory: string;
    readonly workspaceID?: string;
    readonly project: {
      readonly id: string;
      readonly directory: string;
      readonly canonical: string;
    };
  }

  export interface LocationPublicRef {
    readonly directory: string;
    readonly workspaceID?: string;
  }

  export interface PluginCommandInvocation {
    readonly sessionID: string;
    readonly prompt: { readonly text: string };
    readonly delivery: "steer" | "queue";
  }

  export interface PluginCommandDefinition {
    readonly name: string;
    readonly description?: string;
    readonly execute: (input: PluginCommandInvocation) => Promise<void>;
  }

  export interface PluginEvent {
    readonly type: string;
    readonly data?: unknown;
    readonly location?: LocationPublicRef;
  }

  export interface ModelRef {
    readonly providerID: string;
    readonly id: string;
    readonly variant?: string;
  }

  export interface ModelInfo {
    readonly id?: string;
    readonly modelID: string;
    readonly providerID: string;
    readonly name: string;
    readonly variant?: string;
  }

  export interface SessionInfo {
    readonly id?: string;
    readonly parentID?: string;
    readonly name?: string;
    readonly title?: string;
    readonly model?: ModelRef;
    readonly location?: LocationPublicRef;
  }

  export interface HookRegistration {
    readonly dispose: () => Promise<void>;
  }

  export interface SessionModelRequestEvent {
    readonly sessionID: string;
    readonly agent: string;
    readonly model: ModelRef;
    readonly kind: "primary" | "compaction" | "title" | "generate";
  }

  export interface SessionRetryEvent {
    readonly sessionID: string;
    readonly agent: string;
    readonly model: ModelRef;
    readonly error: unknown;
    readonly attempt: number;
    decision:
      | { readonly retry: false }
      | { readonly retry: true; readonly delay: number };
  }

  export interface SessionPromptEvent {
    readonly sessionID: string;
    readonly messageID: string;
    readonly metadata?: Record<string, unknown>;
  }

  export interface PluginContext {
    readonly location: LocationInfo;
    readonly model?: {
      readonly list: (opts?: unknown) => Promise<{
        readonly data: readonly ModelInfo[];
      }>;
    };
    readonly command: {
      readonly transform: (
        callback: (editor: {
          readonly add: (definition: PluginCommandDefinition) => void;
        }) => void,
      ) => Promise<{ readonly dispose: () => Promise<void> }>;
    };
    readonly session: {
      readonly get: (opts: {
        readonly sessionID: string;
      }) => Promise<SessionInfo | null>;
      readonly switchModel: (opts: {
        readonly sessionID: string;
        readonly model: ModelRef;
      }) => Promise<void>;
      readonly hook: {
        (
          name: "retry",
          callback: (event: SessionRetryEvent) => void | Promise<void>,
        ): Promise<HookRegistration>;
        (
          name: "model.request",
          callback: (event: SessionModelRequestEvent) => void | Promise<void>,
        ): Promise<HookRegistration>;
        (
          name: "prompt",
          callback: (event: SessionPromptEvent) => void | Promise<void>,
        ): Promise<HookRegistration>;
      };
      readonly synthetic: (opts: {
        readonly sessionID: string;
        readonly text: string;
        readonly metadata?: Record<string, unknown>;
      }) => Promise<unknown>;
    };
    readonly event: {
      readonly subscribe: (opts?: {
        readonly signal?: AbortSignal;
        readonly types?: readonly string[];
      }) => AsyncIterable<PluginEvent>;
    };
  }

  export interface PluginDefineOptions {
    readonly id: string;
    readonly setup: (
      ctx: PluginContext,
    ) => void | Cleanup | Promise<void | Cleanup>;
  }

  export interface Plugin {
    readonly define: (options: PluginDefineOptions) => unknown;
  }

  export const Plugin: Plugin;
}
