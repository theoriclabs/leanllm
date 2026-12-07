import Leanllm
import Std.Http.Server

/-!
Unit and loopback HTTP integration tests for subscription OAuth hardening (THE-399):
  (a) Gemini `codeAssistProject` `generationConfig` encoding (`temperature`, `maxOutputTokens`,
      `topP`, `stopSequences`, plus coexistence with structured output `ResponseFormat`),
  (b) `:loadCodeAssist` project-ID caching and GitHub Copilot session-token caching (`expiresAt - 60s`),
  (c) `onTokenRefreshed` callback invocation + cross-process/concurrent POSIX `flock` persistence
      across OpenAI, Claude, and Gemini (`.geminiCliFile` & cloud `source := none`),
  (d) `callStreamWithSession` with explicit `resolvedAuth` & `allowAmbientCredentials = false`.
-/

open Lean Std LeanHttp Std.Http Std.Async Leanllm

namespace LeanllmTests.OAuth

structure Results where
  passed : Nat := 0
  failed : List String := []

abbrev TestM := StateT Results IO

private def check (name : String) (cond : Bool) (detail : String := "") : TestM Unit := do
  if cond then
    modify fun r => { r with passed := r.passed + 1 }
  else
    IO.eprintln s!"FAIL [OAuth] {name}{if detail.isEmpty then "" else s!": {detail}"}"
    modify fun r => { r with failed := r.failed ++ [name] }

private def checkEq [BEq α] [Repr α] (name : String) (got expected : α) : TestM Unit :=
  check name (got == expected) s!"got {repr got}, expected {repr expected}"

private structure MockCounters where
  openaiRefreshHits  : Std.Mutex Nat
  claudeRefreshHits  : Std.Mutex Nat
  googleRefreshHits  : Std.Mutex Nat
  loadCodeAssistHits : Std.Mutex Nat
  copilotHits        : Std.Mutex Nat
  lastGeminiStreamReq : Std.Mutex String
  lastCodexHeaders    : Std.Mutex (String × String × String)

private def mkMockCounters : IO MockCounters := do
  return {
    openaiRefreshHits   := ← Std.Mutex.new 0
    claudeRefreshHits   := ← Std.Mutex.new 0
    googleRefreshHits   := ← Std.Mutex.new 0
    loadCodeAssistHits  := ← Std.Mutex.new 0
    copilotHits         := ← Std.Mutex.new 0
    lastGeminiStreamReq := ← Std.Mutex.new ""
    lastCodexHeaders    := ← Std.Mutex.new ("", "", "")
  }

private def bump (m : Std.Mutex Nat) : IO Nat :=
  m.atomically do
    let next := (← get) + 1
    set next
    return next

private def readMutex (m : Std.Mutex α) : TestM α :=
  liftM (m := IO) (m.atomically get)

private def jsonResp (status : Status) (j : Json) : ContextAsync (Response Body.Any) := do
  let full ← (Response.withStatus status)
    |>.header Header.Name.contentType (Header.Value.ofString! "application/json")
    |>.fromBytes j.compress.toUTF8
  return full

private def sseResp (ssePayload : String) : ContextAsync (Response Body.Any) := do
  let full ← (Response.withStatus .ok)
    |>.header Header.Name.contentType (Header.Value.ofString! "text/event-stream")
    |>.fromBytes ssePayload.toUTF8
  return full

private def mockHandler (counters : MockCounters) (req : Std.Http.Request Body.Stream) :
    ContextAsync (Response Body.Any) := do
  let rawPath := toString req.line.uri.path
  let bodyBytes ← Body.Stream.readAll req.body
  let bodyStr := (String.fromUTF8? bodyBytes).getD ""
  if rawPath == "/oauth/openai" then
    -- Small sleep so concurrent tasks contend on POSIX `flock`
    IO.sleep 25
    let n ← bump counters.openaiRefreshHits
    jsonResp .ok (Json.mkObj [
      ("access_token", toJson s!"oa-access-{n}"),
      ("refresh_token", toJson s!"oa-refresh-{n}"),
      ("expires_in", toJson (3600 : Int))
    ])
  else if rawPath == "/oauth/claude" then
    IO.sleep 25
    let n ← bump counters.claudeRefreshHits
    jsonResp .ok (Json.mkObj [
      ("access_token", toJson s!"cl-access-{n}"),
      ("refresh_token", toJson s!"cl-refresh-{n}"),
      ("expires_in", toJson (3600 : Int)),
      ("scope", toJson "user:profile user:inference")
    ])
  else if rawPath == "/oauth/google" then
    IO.sleep 25
    let n ← bump counters.googleRefreshHits
    jsonResp .ok (Json.mkObj [
      ("access_token", toJson s!"gm-access-{n}"),
      ("refresh_token", toJson s!"gm-refresh-{n}"),
      ("expires_in", toJson (3600 : Int))
    ])
  else if rawPath.endsWith ":loadCodeAssist" then
    let n ← bump counters.loadCodeAssistHits
    jsonResp .ok (Json.mkObj [
      ("cloudaicompanionProject", Json.mkObj [("id", toJson s!"companion-proj-{n}")])
    ])
  else if rawPath == "/copilot_internal/v2/token" then
    let n ← bump counters.copilotHits
    let authHdr := req.line.headers.get? Header.Name.authorization |>.map toString |>.getD ""
    let nowSecs := (← Auth.nowMs) / 1000
    let expSecs := if authHdr.contains "ghu_short" then nowSecs + 20 else nowSecs + 1800
    jsonResp .ok (Json.mkObj [
      ("token", toJson s!"copilot-bearer-{n}"),
      ("expires_at", toJson expSecs)
    ])
  else if rawPath == "/responses" then
    let authHdr := req.line.headers.get? Header.Name.authorization |>.map toString |>.getD ""
    let origHdr := req.line.headers.get? (Header.Name.ofString! "originator") |>.map toString |>.getD ""
    let acctHdr := req.line.headers.get? (Header.Name.ofString! "chatgpt-account-id") |>.map toString |>.getD ""
    counters.lastCodexHeaders.atomically (set (authHdr, origHdr, acctHdr))
    let sse :=
      "event: response.output_text.delta\ndata: {\"type\":\"response.output_text.delta\",\"delta\":\"Hello\"}\n\n" ++
      "event: response.output_text.delta\ndata: {\"type\":\"response.output_text.delta\",\"delta\":\" cloud\"}\n\n" ++
      "event: response.output_text.delta\ndata: {\"type\":\"response.output_text.delta\",\"delta\":\" Wybe!\"}\n\n" ++
      "data: [DONE]\n\n"
    sseResp sse
  else if rawPath == "/v1/messages" then
    let sse :=
      "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"delta\":{\"type\":\"text_delta\",\"text\":\"Claude \"}}\n\n" ++
      "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"delta\":{\"type\":\"text_delta\",\"text\":\"stream OK\"}}\n\n"
    sseResp sse
  else if rawPath.endsWith ":streamGenerateContent" then
    counters.lastGeminiStreamReq.atomically (set bodyStr)
    let sse :=
      "data: {\"response\":{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Gemini \"}]}}]}}\n\n" ++
      "data: {\"response\":{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"CodeAssist OK\"}]}}]}}\n\n"
    sseResp sse
  else
    jsonResp .notFound (Json.mkObj [("error", toJson s!"unhandled path {rawPath}")])

/-- (a) Test `encodeGeminiGenerate` preserves `generationConfig` inside `request` when `codeAssistProject.isSome`. -/
private def testGeminiCodeAssistGenerationConfig : TestM Unit := do
  let creds : OAuthCredentials := { accessToken := "ya29.test" }
  let cfg : ModelConfig := {
    model       := .gemini .flash3_5
    temperature := some 0.25
    maxTokens   := some 512
    topP        := some 0.9
    stop        := ["END_BLOCK", "STOP_NOW"]
  }
  let msgs := [Message.system "Follow spec.", Message.user "Prove lemma."]
  let .ok j := Codec.encodeRequestWithAuth cfg msgs (some (.geminiOAuth creds "proj-ca-99"))
    | do check "encodeRequestWithAuth geminiOAuth succeeded" false; return
  checkEq "geminiOAuth top-level project" ((j.getObjValAs? String "project").toOption) (some "proj-ca-99")
  let some reqObj := (j.getObjVal? "request").toOption
    | do check "geminiOAuth has request envelope" false; return
  let some genCfg := (reqObj.getObjVal? "generationConfig").toOption
    | do check "geminiOAuth preserves request.generationConfig" false; return
  checkEq "geminiOAuth maxOutputTokens" ((genCfg.getObjValAs? Nat "maxOutputTokens").toOption) (some 512)
  checkEq "geminiOAuth temperature" ((genCfg.getObjValAs? Float "temperature").toOption) (some 0.25)
  checkEq "geminiOAuth topP" ((genCfg.getObjValAs? Float "topP").toOption) (some 0.9)
  checkEq "geminiOAuth stopSequences" ((genCfg.getObjValAs? (Array String) "stopSequences").toOption)
    (some #["END_BLOCK", "STOP_NOW"])

  -- Also verify Antigravity OAuth + structured `ResponseFormat` merges cleanly into `request.generationConfig`
  let schema := Json.mkObj [("type", "object"), ("properties", Json.mkObj [("ok", Json.mkObj [("type", "boolean")])])]
  let cfgStruct : ModelConfig := {
    cfg with
    provider := .antigravity
    responseFormat := some { name := "ans", schema }
  }
  let .ok jAg := Codec.encodeRequestWithAuth cfgStruct msgs (some (.antigravityOAuth creds "proj-ag-7"))
    | do check "encodeRequestWithAuth antigravityOAuth + responseFormat" false; return
  let some reqAg := (jAg.getObjVal? "request").toOption >>= fun r => (r.getObjVal? "generationConfig").toOption
    | do check "antigravityOAuth has request.generationConfig" false; return
  checkEq "antigravityOAuth keeps maxOutputTokens alongside responseJsonSchema"
    ((reqAg.getObjValAs? Nat "maxOutputTokens").toOption) (some 512)
  checkEq "antigravityOAuth sets responseMimeType"
    ((reqAg.getObjValAs? String "responseMimeType").toOption) (some "application/json")

/-- (b), (c), (d) Loopback HTTP tests for caching, `flock` + `onTokenRefreshed`, and `callStreamWithSession`. -/
private def testLoopbackOAuthAndStreaming : TestM Unit := do
  let counters ← liftM mkMockCounters
  let addr : Net.SocketAddress := .v4 { addr := Net.IPv4Addr.ofParts 127 0 0 1, port := 0 }
  let server ← liftM <| Async.block do
    Server.serve addr (Server.Handler.ofFn (mockHandler counters)) { generateDate := false }
  let some bound := server.localAddr
    | do check "loopback server bound" false; return
  let port := bound.port
  let baseHttp := s!"http://127.0.0.1:{port}"

  let tmpDir : System.FilePath := ⟨s!"/tmp/leanllm-oauth-test-{← liftM (m := IO) IO.monoNanosNow}"⟩
  liftM (m := IO) <| IO.FS.createDirAll tmpDir
  liftM (m := IO) <| Auth.Other.clearCodeAssistProjectCache
  liftM (m := IO) <| Auth.Other.clearCopilotTokenCache
  liftM (m := IO) <| Leanllm.oauthEndpointOverrides.atomically (set ({
    openaiTokenUrl  := some s!"{baseHttp}/oauth/openai"
    claudeTokenUrl  := some s!"{baseHttp}/oauth/claude"
    googleTokenUrl  := some s!"{baseHttp}/oauth/google"
    copilotTokenUrl := some s!"{baseHttp}/copilot_internal/v2/token"
  } : Leanllm.OAuthEndpointOverrides))

  try
    let .ok session ← liftM LeanHttp.Session.new
      | do check "LeanHttp.Session.new" false; return
    try
      -- (b.1) `:loadCodeAssist` project-ID caching: 5 calls for same account -> 1 HTTP call
      let codeAssistBase := s!"{baseHttp}/v1internal"
      let mut projs : List String := []
      for _ in [0:5] do
        let .ok p ← liftM <| ExceptT.run (Auth.Other.resolveCodeAssistProject codeAssistBase "ya29.acc-alpha" "IDE_UNSPECIFIED" (some session) (some "alpha@example.com"))
          | do check "resolveCodeAssistProject alpha" false; return
        projs := projs ++ [p]
      checkEq "all 5 loadCodeAssist calls returned companion-proj-1"
        projs (List.replicate 5 "companion-proj-1")
      let hits1 ← readMutex counters.loadCodeAssistHits
      checkEq "loadCodeAssist hit server exactly once across 5 calls" hits1 1

      -- Distinct account triggers a second `:loadCodeAssist` call
      let .ok p2 ← liftM <| ExceptT.run (Auth.Other.resolveCodeAssistProject codeAssistBase "ya29.acc-beta" "IDE_UNSPECIFIED" (some session) (some "beta@example.com"))
        | do check "resolveCodeAssistProject beta" false; return
      checkEq "second distinct account got companion-proj-2" p2 "companion-proj-2"
      let hits2 ← readMutex counters.loadCodeAssistHits
      checkEq "loadCodeAssist hit count == 2 after second account" hits2 2

      -- (b.2) GitHub Copilot bearer token exchange caching until `expiresAt - 60s`
      for _ in [0:5] do
        let .ok tok ← liftM <| ExceptT.run (Auth.Other.exchangeCopilotBearerToken (some session) none (some "ghu_valid_account_123"))
          | do check "exchangeCopilotBearerToken cached" false; return
        checkEq "cached Copilot bearer token" tok "copilot-bearer-1"
      let cpHits1 ← readMutex counters.copilotHits
      checkEq "Copilot token exchange hit server once across 5 calls" cpHits1 1

      -- Token within 60s of expiry (`expires_at = now + 20s`) must NOT be served stale on subsequent call
      let .ok short1 ← liftM <| ExceptT.run (Auth.Other.exchangeCopilotBearerToken (some session) none (some "ghu_short_ttl_account"))
        | do check "exchangeCopilotBearerToken short1" false; return
      let .ok short2 ← liftM <| ExceptT.run (Auth.Other.exchangeCopilotBearerToken (some session) none (some "ghu_short_ttl_account"))
        | do check "exchangeCopilotBearerToken short2" false; return
      check "near-expiry (<60s) Copilot token re-exchanged on next turn" (short1 != short2)

      -- (c.1) OpenAI concurrent `flock` refresh + `onTokenRefreshed` + disk persistence
      let now ← liftM Auth.nowMs
      let codexFile := tmpDir / "codex_auth.json"
      liftM <| Auth.writeJsonFileAtomic codexFile (Json.mkObj [
        ("tokens", Json.mkObj [
          ("access_token", "oa-expired-0"),
          ("refresh_token", "oa-refresh-0"),
          ("client_id", "app_test_client"),
          ("account_id", "acct_wybe_test"),
          ("expires_at", toJson (now - 10000))
        ])
      ])
      let oaExpired : OAuthCredentials := {
        accessToken  := "oa-expired-0"
        refreshToken := "oa-refresh-0"
        clientId     := some "app_test_client"
        accountId    := some "acct_wybe_test"
        expiresAtMs  := some (now - 10000)
        source       := some (.codexCliFile codexFile)
      }
      let oaCallbacks ← liftM <| Std.Mutex.new ([] : List ResolvedAuth)
      let oaHook : TokenRefreshCallback := fun a => oaCallbacks.atomically (modify (· ++ [a]))
      let oaTasks ← liftM <| (List.range 6).mapM fun _ => IO.asTask (prio := .dedicated) do
        ExceptT.run (Auth.OpenAI.refreshCredentials oaExpired none (some oaHook))
      for t in oaTasks do
        match ← liftM (IO.ofExcept (← IO.wait t)) with
        | .ok c =>
          checkEq "OpenAI flock concurrent caller got oa-access-1" c.accessToken "oa-access-1"
          checkEq "OpenAI flock concurrent caller got oa-refresh-1" c.refreshToken "oa-refresh-1"
        | .error e => check s!"OpenAI flock refresh succeeded ({repr e})" false
      let oaHits ← readMutex counters.openaiRefreshHits
      checkEq "OpenAI flock serialized 6 concurrent refreshes into 1 HTTP call" oaHits 1
      let oaCbList ← readMutex oaCallbacks
      checkEq "OpenAI onTokenRefreshed fired exactly once for the winning rotation" oaCbList.length 1
      let some savedCodex ← liftM (Auth.OpenAI.loadFromSource? (.codexCliFile codexFile))
        | do check "reloaded rotated codex_auth.json" false; return
      checkEq "rotated OpenAI refresh_token persisted to disk" savedCodex.refreshToken "oa-refresh-1"

      -- (c.2) Claude `flock` refresh + `onTokenRefreshed` + `.claudeCodeFile` persistence
      let claudeFile := tmpDir / "claude_credentials.json"
      liftM <| Auth.writeJsonFileAtomic claudeFile (Json.mkObj [
        ("claudeAiOauth", Json.mkObj [
          ("accessToken", "cl-expired-0"),
          ("refreshToken", "cl-refresh-0"),
          ("expiresAt", toJson (now - 10000))
        ])
      ])
      let clExpired : OAuthCredentials := {
        accessToken  := "cl-expired-0"
        refreshToken := "cl-refresh-0"
        expiresAtMs  := some (now - 10000)
        source       := some (.claudeCodeFile claudeFile)
      }
      let clCallbacks ← liftM <| Std.Mutex.new ([] : List ResolvedAuth)
      let clHook : TokenRefreshCallback := fun a => clCallbacks.atomically (modify (· ++ [a]))
      let clTasks ← liftM <| (List.range 4).mapM fun _ => IO.asTask (prio := .dedicated) do
        ExceptT.run (Auth.Claude.refreshCredentials clExpired none (some clHook))
      for t in clTasks do
        match ← liftM (IO.ofExcept (← IO.wait t)) with
        | .ok c => checkEq "Claude flock caller got cl-access-1" c.accessToken "cl-access-1"
        | .error e => check s!"Claude flock refresh succeeded ({repr e})" false
      let clHits ← readMutex counters.claudeRefreshHits
      checkEq "Claude flock serialized 4 concurrent refreshes into 1 HTTP call" clHits 1
      let clCbList ← readMutex clCallbacks
      checkEq "Claude onTokenRefreshed fired once" clCbList.length 1
      let some savedClaude ← liftM (Auth.Claude.loadFromSource? (.claudeCodeFile claudeFile))
        | do check "reloaded rotated claude_credentials.json" false; return
      checkEq "rotated Claude refreshToken persisted to disk" savedClaude.refreshToken "cl-refresh-1"

      -- (c.3) Gemini `.geminiCliFile` refresh + `flock` persistence
      let geminiCliFile := tmpDir / "oauth_creds.json"
      liftM <| Auth.writeJsonFileAtomic geminiCliFile (Json.mkObj [
        ("access_token", "gm-expired-0"),
        ("refresh_token", "gm-refresh-0"),
        ("expiry_date", toJson (now - 10000)),
        ("scope", "https://www.googleapis.com/auth/cloud-platform")
      ])
      let gmExpiredFile : OAuthCredentials := {
        accessToken  := "gm-expired-0"
        refreshToken := "gm-refresh-0"
        expiresAtMs  := some (now - 10000)
        source       := some (.geminiCliFile geminiCliFile)
      }
      let gmFileCallbacks ← liftM <| Std.Mutex.new ([] : List ResolvedAuth)
      let (gmCid, gmSec) ← liftM (Auth.Other.resolveGeminiClientCreds gmExpiredFile)
      let gmTasks ← liftM <| (List.range 4).mapM fun _ => IO.asTask (prio := .dedicated) do
        ExceptT.run (Auth.Other.refreshGoogleOAuth gmCid gmSec gmExpiredFile none
          (some fun a => gmFileCallbacks.atomically (modify (· ++ [a]))))
      for t in gmTasks do
        match ← liftM (IO.ofExcept (← IO.wait t)) with
        | .ok c => checkEq "Gemini flock caller got gm-access-1" c.accessToken "gm-access-1"
        | .error e => check s!"Gemini flock refresh succeeded ({repr e})" false
      let gmHits1 ← readMutex counters.googleRefreshHits
      checkEq "Gemini flock serialized 4 concurrent refreshes into 1 HTTP call" gmHits1 1
      let some savedGeminiCli ← liftM (Auth.Other.loadGoogleFromSource? (.geminiCliFile geminiCliFile))
        | do check "reloaded rotated .gemini/oauth_creds.json" false; return
      checkEq "rotated Gemini refresh_token persisted to .geminiCliFile" savedGeminiCli.refreshToken "gm-refresh-1"

      -- (d.1) `callStreamWithSession` with `allowAmbientCredentials = false` and `resolvedAuth = none` rejects ambient auth
      let strictCodexCfg : ModelConfig := {
        model                   := .openai .gpt5_4
        baseUrl                 := some baseHttp
        allowAmbientCredentials := false
      }
      let ambientRes ← liftM <| ExceptT.run (callStreamWithSession strictCodexCfg [Message.user "hi"] (fun _ => pure ()) (some session) none)
      match ambientRes with
      | .error (.auth .missingApiKey _) =>
        check "callStreamWithSession rejects missing tenant auth when allowAmbientCredentials = false" true
      | other =>
        check s!"expected missingApiKey when allowAmbientCredentials = false, got {repr other}" false

      -- (d.2) `callStreamWithSession` with explicit `resolvedAuth` (OpenAI Codex OAuth SSE)
      let codexStreamChunks ← liftM <| IO.mkRef ([] : List String)
      let codexCreds : OAuthCredentials := {
        accessToken := "oa-explicit-tenant-tok"
        accountId   := some "acct_cloud_pool_1"
      }
      let .ok codexText ← liftM <| ExceptT.run (callStreamWithSession strictCodexCfg [Message.user "ping"]
          (fun d => codexStreamChunks.modify (· ++ [d])) (some session) (some (.openaiOAuth codexCreds)))
        | do check "callStreamWithSession with explicit openaiOAuth" false; return
      checkEq "OpenAI OAuth stream concatenated text" codexText "Hello cloud Wybe!"
      let gotChunks ← liftM (m := IO) codexStreamChunks.get
      checkEq "OpenAI OAuth stream delta chunks" gotChunks ["Hello", " cloud", " Wybe!"]
      let (seenAuth, seenOrig, seenAcct) ← readMutex counters.lastCodexHeaders
      checkEq "OpenAI OAuth stream sent explicit bearer" seenAuth "Bearer oa-explicit-tenant-tok"
      checkEq "OpenAI OAuth stream sent originator" seenOrig "codex_cli_rs"
      checkEq "OpenAI OAuth stream sent chatgpt-account-id" seenAcct "acct_cloud_pool_1"

      -- (d.3) `callStreamWithSession` with explicit `resolvedAuth` (Claude OAuth SSE)
      let strictClaudeCfg : ModelConfig := {
        model                   := .claude .sonnet5_5
        baseUrl                 := some baseHttp
        allowAmbientCredentials := false
      }
      let .ok claudeText ← liftM <| ExceptT.run (callStreamWithSession strictClaudeCfg [Message.user "ping"]
          (fun _ => pure ()) (some session) (some (.claudeOAuth { accessToken := "cl-tenant-tok" })))
        | do check "callStreamWithSession with explicit claudeOAuth" false; return
      checkEq "Claude OAuth stream concatenated text" claudeText "Claude stream OK"

      -- (d.4) `callStreamWithSession` with expired cloud `geminiOAuth` (`source := none`, empty `projectId`)
      -- verifies automatic refresh + `onTokenRefreshed` + cached `:loadCodeAssist` + `generationConfig` on stream!
      let cloudGmCallbacks ← liftM <| Std.Mutex.new ([] : List ResolvedAuth)
      let strictGeminiCfg : ModelConfig := {
        model                   := .gemini .flash3_5
        baseUrl                 := some s!"{baseHttp}/v1internal"
        maxTokens               := some 321
        allowAmbientCredentials := false
        onTokenRefreshed        := some fun a => cloudGmCallbacks.atomically (modify (· ++ [a]))
      }
      let expiredCloudGm : OAuthCredentials := {
        accessToken  := "gm-cloud-expired"
        refreshToken := "gm-cloud-refresh-init"
        email        := some "alpha@example.com" -- hits cached `companion-proj-1` from (b.1)!
        expiresAtMs  := some (now - 5000)
        source       := none
      }
      let .ok geminiText ← liftM <| ExceptT.run (callStreamWithSession strictGeminiCfg [Message.user "stream gemini"]
          (fun _ => pure ()) (some session) (some (.geminiOAuth expiredCloudGm "")))
        | do check "callStreamWithSession with expired cloud geminiOAuth" false; return
      checkEq "Gemini CodeAssist stream text" geminiText "Gemini CodeAssist OK"
      let gmCbList ← readMutex cloudGmCallbacks
      checkEq "cloud Gemini onTokenRefreshed fired during callStreamWithSession" gmCbList.length 1
      if let [ResolvedAuth.geminiOAuth rotatedCreds rotatedProj] := gmCbList then
        checkEq "cloud Gemini callback carried new accessToken" rotatedCreds.accessToken "gm-access-2"
        checkEq "cloud Gemini callback carried cached project" rotatedProj "companion-proj-1"
      else
        check "cloud Gemini callback variant was geminiOAuth" false
      -- Confirm `:loadCodeAssist` was NOT called again (still 2 from (b.1))!
      let hitsAfterStream ← readMutex counters.loadCodeAssistHits
      checkEq "stream reused cached cloudaicompanionProject (zero extra loadCodeAssist calls)" hitsAfterStream 2
      -- Confirm streamed request body contained `generationConfig.maxOutputTokens == 321`!
      let rawStreamBody ← readMutex counters.lastGeminiStreamReq
      if let .ok streamJson := Json.parse rawStreamBody then
        let maxOut := (streamJson.getObjVal? "request").toOption
          >>= fun r => (r.getObjVal? "generationConfig").toOption
          >>= fun g => (g.getObjValAs? Nat "maxOutputTokens").toOption
        checkEq "Gemini CodeAssist stream body preserved request.generationConfig.maxOutputTokens" maxOut (some 321)
      else
        check "Gemini CodeAssist stream body was valid JSON" false
    finally
      liftM (m := IO) session.close
  finally
    liftM (m := IO) <| Leanllm.oauthEndpointOverrides.atomically (set ({} : Leanllm.OAuthEndpointOverrides))
    liftM (m := IO) <| Async.block server.shutdownAndWait
    liftM (m := IO) <| try IO.FS.removeDirAll tmpDir catch _ => pure ()

def run : IO (Nat × List String) := do
  let ((), r) ← (do
    testGeminiCodeAssistGenerationConfig
    testLoopbackOAuthAndStreaming
  ).run {}
  return (r.passed, r.failed)

end LeanllmTests.OAuth
