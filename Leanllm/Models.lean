import Leanllm.Provider
import Leanllm.Message
import Leanllm.Auth
import Leanllm.ResponseFormat

namespace Leanllm

/-- Default token limit helper (256k = 262,144 tokens) for callers that want an explicit ceiling. -/
def defaultTokenLimit : Nat := 262144

structure ModelConfig where
  model       : Model
  provider    : Provider      := .direct
  wireApi     : WireApi       := .auto
  auth        : AuthMode      := .auto
  temperature : Option Float  := none
  maxTokens   : Option Nat    := none
  topP        : Option Float  := none
  stop        : List String   := []
  tools       : List ToolSpec := []
  apiKey      : Option String := none
  baseUrl     : Option String := none
  /-- Ask for JSON output following a schema (see `Leanllm.Structured`). `none` leaves requests unchanged. -/
  responseFormat : Option ResponseFormat := none
  /-- Allow discovering ambient host credentials (env vars, `~/.codex`, `~/.claude`, `~/.jcode`).
      Set `false` in multi-tenant / cloud daemons so only explicit caller credentials are used. -/
  allowAmbientCredentials : Bool := true
  /-- Optional callback invoked whenever OAuth token refresh rotates credentials. -/
  onTokenRefreshed : Option TokenRefreshCallback := none

instance : Inhabited ModelConfig where
  default := { model := default }

instance : BEq ModelConfig where
  beq a b :=
    a.model == b.model &&
    a.provider == b.provider &&
    a.wireApi == b.wireApi &&
    a.auth == b.auth &&
    a.temperature == b.temperature &&
    a.maxTokens == b.maxTokens &&
    a.topP == b.topP &&
    a.stop == b.stop &&
    a.tools == b.tools &&
    a.apiKey == b.apiKey &&
    a.baseUrl == b.baseUrl &&
    a.responseFormat == b.responseFormat &&
    a.allowAmbientCredentials == b.allowAmbientCredentials &&
    a.onTokenRefreshed.isSome == b.onTokenRefreshed.isSome

instance : Repr ModelConfig where
  reprPrec c _ :=
    let hookStr := if c.onTokenRefreshed.isSome then "some <fn>" else "none"
    s!"\{ model := {reprStr c.model}, provider := {reprStr c.provider}, wireApi := {reprStr c.wireApi}, " ++
    s!"auth := {reprStr c.auth}, temperature := {reprStr c.temperature}, maxTokens := {reprStr c.maxTokens}, " ++
    s!"topP := {reprStr c.topP}, stop := {reprStr c.stop}, tools := {reprStr c.tools}, " ++
    s!"apiKey := {reprStr c.apiKey}, baseUrl := {reprStr c.baseUrl}, " ++
    s!"responseFormat := {reprStr c.responseFormat}, allowAmbientCredentials := {reprStr c.allowAmbientCredentials}, " ++
    s!"onTokenRefreshed := {hookStr} }"

namespace ModelConfig

/-- Effective `WireApi` after resolving `.auto` against `provider`, `model`, and `auth`. -/
def effectiveWireApi (cfg : ModelConfig) : WireApi :=
  match cfg.wireApi with
  | .auto =>
    match cfg.provider, cfg.model, cfg.auth with
    | .direct, .openai _, .oauth _ => .openaiResponses
    | _, _, _ => cfg.provider.defaultWireApi cfg.model
  | api => api

/-- Effective `WireApi` taking into account the resolved runtime credential
    (e.g. when `AuthMode.auto` resolves to `ResolvedAuth.openaiOAuth`, which requires `.openaiResponses`). -/
def effectiveWireApiForAuth (cfg : ModelConfig) (resolved : ResolvedAuth) : WireApi :=
  match cfg.wireApi, resolved with
  | .auto, .openaiOAuth _ => .openaiResponses
  | _, _                  => cfg.effectiveWireApi

/-- Effective model identifier string for the configured `provider`. -/
def effectiveModelId (cfg : ModelConfig) : String :=
  cfg.provider.resolveModelId cfg.model

end ModelConfig
end Leanllm
