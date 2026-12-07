import Lean.Data.Json
import LeanHttp
import Leanllm.Auth

namespace Leanllm.Auth.OpenAI

open Lean LeanHttp Std.Http

def tokenUrl : String := "https://auth.openai.com/oauth/token"
def defaultClientId : String := "app_EMoamEEZ73f0CkXaXp7hrann"
def chatGptResponsesUrl : String := "https://chatgpt.com/backend-api/codex/responses"
def originator : String := "codex_cli_rs"

private def getStr? (j : Json) (k : String) : Option String :=
  (j.getObjValAs? String k).toOption.map (·.trimAscii.toString) |>.filter (!·.isEmpty)

private def getInt? (j : Json) (k : String) : Option Int :=
  (j.getObjValAs? Int k).toOption

private def enrichFromJwt (creds : OAuthCredentials) : OAuthCredentials :=
  let clientId := creds.clientId
    |>.or (Auth.jwtClientId? creds.accessToken)
    |>.or (creds.idToken >>= Auth.jwtClientId?)
  let accountId := creds.accountId
    |>.or (creds.idToken >>= Auth.jwtChatGptAccountId?)
    |>.or (Auth.jwtChatGptAccountId? creds.accessToken)
  let email := creds.email
    |>.or (creds.idToken >>= Auth.jwtEmail?)
    |>.or (Auth.jwtEmail? creds.accessToken)
  let expiresAtMs := creds.expiresAtMs
    |>.or (Auth.jwtExpiresAtMs? creds.accessToken)
  { creds with clientId, accountId, email, expiresAtMs }

/-- Resolve the OAuth `client_id` from `creds`, environment variables, or the Codex public client ID. -/
def resolveClientId (creds : OAuthCredentials) : ExceptT LLMError IO String := do
  if let some cid := creds.clientId then
    if !cid.isEmpty then return cid
  if let some envCid ← liftM (Auth.firstEnvVar? ["LEANLLM_OPENAI_CLIENT_ID", "OPENAI_OAUTH_CLIENT_ID"]) then
    return envCid
  return defaultClientId

private def parseJcodeFileAt (path : System.FilePath) (requestedAccount : Option String := none) :
    IO (Option OAuthCredentials) := do
  let some root ← Auth.readJsonFile? path | return none
  let some accounts := (root.getObjValAs? (Array Json) "openai_accounts").toOption | return none
  if accounts.isEmpty then return none
  let activeLabel := requestedAccount.or (getStr? root "active_openai_account")
  let chosen := match activeLabel with
    | some label => accounts.find? (fun a => getStr? a "label" == some label) |>.or accounts[0]?
    | none       => accounts[0]?
  let some acc := chosen | return none
  let some accessToken := getStr? acc "access_token" | return none
  let refreshToken := (getStr? acc "refresh_token").getD ""
  let label := (getStr? acc "label").getD "openai-1"
  return some <| enrichFromJwt {
    accessToken
    refreshToken
    idToken     := getStr? acc "id_token"
    clientId    := getStr? acc "client_id"
    accountId   := getStr? acc "account_id"
    email       := getStr? acc "email"
    expiresAtMs := getInt? acc "expires_at"
    source      := some (.jcodeOpenAiFile path label)
  }

private def parseCodexCliFileAt (path : System.FilePath) : IO (Option OAuthCredentials) := do
  let some root ← Auth.readJsonFile? path | return none
  let tokObj := (root.getObjVal? "tokens").toOption.getD root
  let some accessToken := getStr? tokObj "access_token" | return none
  let refreshToken := (getStr? tokObj "refresh_token").getD ""
  if refreshToken.isEmpty && (getStr? tokObj "id_token").isNone then
    return none
  return some <| enrichFromJwt {
    accessToken
    refreshToken
    idToken     := getStr? tokObj "id_token"
    clientId    := (getStr? tokObj "client_id").or (getStr? root "client_id")
    accountId   := getStr? tokObj "account_id"
    expiresAtMs := getInt? tokObj "expires_at"
    source      := some (.codexCliFile path)
  }

private def parseOpenCodeFileAt (path : System.FilePath) (preferredKey : Option String := none) :
    IO (Option OAuthCredentials) := do
  let some root ← Auth.readJsonFile? path | return none
  let keys := match preferredKey with
    | some k => [k]
    | none   => ["openai-codex", "openai_codex", "openai"]
  for key in keys do
    if let .ok entry := root.getObjVal? key then
      if let some accessToken := (getStr? entry "access").or (getStr? entry "access_token") then
        let refreshToken := (getStr? entry "refresh").or (getStr? entry "refresh_token") |>.getD ""
        if !refreshToken.isEmpty then
          return some <| enrichFromJwt {
            accessToken
            refreshToken
            clientId    := getStr? entry "client_id"
            expiresAtMs := (getInt? entry "expires").or (getInt? entry "expires_at")
            source      := some (.opencodeFile path key)
          }
  return none

/-- Reload OpenAI OAuth credentials from a known `CredentialSource`. -/
def loadFromSource? : CredentialSource → IO (Option OAuthCredentials)
  | .codexCliFile path      => parseCodexCliFileAt path
  | .jcodeOpenAiFile path l => parseJcodeFileAt path (some l)
  | .opencodeFile path key  => parseOpenCodeFileAt path (some key)
  | _                       => pure none

/-- Load OpenAI OAuth credentials from `~/.jcode/openai-auth.json`. -/
def loadFromJcodeFile (requestedAccount : Option String := none) : IO (Option OAuthCredentials) := do
  let some path ← Auth.userHomePath ".jcode/openai-auth.json" | return none
  parseJcodeFileAt path requestedAccount

/-- Load OpenAI OAuth credentials from `~/.codex/auth.json`. -/
def loadFromCodexCliFile : IO (Option OAuthCredentials) := do
  let some path ← Auth.userHomePath ".codex/auth.json" | return none
  parseCodexCliFileAt path

/-- Load OpenAI OAuth credentials from `~/.local/share/opencode/auth.json`. -/
def loadFromOpenCodeFile : IO (Option OAuthCredentials) := do
  let some path ← Auth.userHomePath ".local/share/opencode/auth.json" | return none
  parseOpenCodeFileAt path none

/-- Persist refreshed OpenAI OAuth credentials back to the source file they came from. -/
def saveRefreshedCredentials (creds : OAuthCredentials) : IO Unit := do
  match creds.source with
  | some (.codexCliFile path) =>
    let root := (← Auth.readJsonFile? path).getD (Json.mkObj [])
    let tokObj := (root.getObjVal? "tokens").toOption.getD (Json.mkObj [])
    let tokObj := tokObj.setObjVal! "access_token" (toJson creds.accessToken)
    let tokObj := if creds.refreshToken.isEmpty then tokObj else tokObj.setObjVal! "refresh_token" (toJson creds.refreshToken)
    let tokObj := match creds.idToken with
      | some idt => tokObj.setObjVal! "id_token" (toJson idt)
      | none     => tokObj
    let tokObj := match creds.accountId with
      | some aid => tokObj.setObjVal! "account_id" (toJson aid)
      | none     => tokObj
    let tokObj := match creds.expiresAtMs with
      | some exp => tokObj.setObjVal! "expires_at" (toJson exp)
      | none     => tokObj
    let updated := root.setObjVal! "tokens" tokObj
    Auth.writeJsonFileAtomic path updated
  | some (.jcodeOpenAiFile path label) =>
    if let some root ← Auth.readJsonFile? path then
      if let some accounts := (root.getObjValAs? (Array Json) "openai_accounts").toOption then
        let updatedAccounts := accounts.map fun acc =>
          if getStr? acc "label" == some label then
            let acc := acc.setObjVal! "access_token" (toJson creds.accessToken)
            let acc := if creds.refreshToken.isEmpty then acc else acc.setObjVal! "refresh_token" (toJson creds.refreshToken)
            let acc := match creds.expiresAtMs with
              | some exp => acc.setObjVal! "expires_at" (toJson exp)
              | none     => acc
            acc
          else acc
        Auth.writeJsonFileAtomic path (root.setObjVal! "openai_accounts" (toJson updatedAccounts))
  | some (.opencodeFile path key) =>
    if let some root ← Auth.readJsonFile? path then
      let entry := (root.getObjVal? key).toOption.getD (Json.mkObj [])
      let entry := entry.setObjVal! "access" (toJson creds.accessToken)
      let entry := if creds.refreshToken.isEmpty then entry else entry.setObjVal! "refresh" (toJson creds.refreshToken)
      let entry := match creds.expiresAtMs with
        | some exp => entry.setObjVal! "expires" (toJson exp)
        | none     => entry
      Auth.writeJsonFileAtomic path (root.setObjVal! key entry)
  | _ => pure ()

private def effectiveTokenUrl (override : Option String := none) : IO String := do
  if let some u := override then
    if !u.isEmpty then return u
  if let some ov ← oauthEndpointOverrides.atomically (return (← get).openaiTokenUrl) then
    if !ov.isEmpty then return ov
  if let some envU ← Auth.firstEnvVar? ["LEANLLM_OPENAI_TOKEN_URL"] then
    return envU
  return tokenUrl

private def refreshCredentialsUnlocked (creds : OAuthCredentials) (session : Option Session)
    (tokenUrlOverride : Option String) : ExceptT LLMError IO OAuthCredentials := do
  if creds.refreshToken.isEmpty then
    throw (.auth .invalidApiKey "OpenAI OAuth token is expired and has no refresh_token")
  let clientId ← resolveClientId creds
  let url ← liftM (effectiveTokenUrl tokenUrlOverride)
  let some uri := URI.parse? url
    | throw (.invalidRequest (.malformedParameters url) "Invalid OpenAI token URL")
  let req : Request := {
    method := .post
    uri    := .absolute uri
    body   := .form [
      ("grant_type", "refresh_token"),
      ("client_id", clientId),
      ("refresh_token", creds.refreshToken)
    ]
    timeouts := { connect := .ofNat 10000, total := .ofNat 30000 }
  }
  let outcome : Outcome Json ← liftM <| match session with
    | some s => s.requestAs req
    | none   => LeanHttp.requestAs req
  match outcome with
  | .transport err =>
    throw (.network (.transport err.detail) (toString err))
  | .status resp =>
    let raw := (String.fromUTF8? resp.body).getD "<non-UTF8>"
    throw (.auth .invalidApiKey s!"OpenAI OAuth token refresh failed (HTTP {resp.statusCode}): {raw}")
  | .decode msg _ =>
    throw (.parse (.invalidJson "<oauth>" msg) s!"OpenAI OAuth refresh decode failed: {msg}")
  | .ok j _ =>
    let some newAccess := getStr? j "access_token"
      | throw (.parse (.unexpectedSchema "OpenAI token response with access_token" j) "Missing access_token")
    let newRefresh := (getStr? j "refresh_token").getD creds.refreshToken
    let newIdToken := (getStr? j "id_token").or creds.idToken
    let expiresInSecs := (getInt? j "expires_in").getD 3600
    let now ← liftM Auth.nowMs
    let refreshed := enrichFromJwt {
      creds with
      accessToken  := newAccess
      refreshToken := newRefresh
      idToken      := newIdToken
      expiresAtMs  := some (now + expiresInSecs * 1000)
    }
    liftM (saveRefreshedCredentials refreshed)
    return refreshed

/-- Refresh an OpenAI OAuth credential bundle using `POST https://auth.openai.com/oauth/token`,
    serializing disk-backed credentials with cross-process `flock` and invoking `onTokenRefreshed`
    whenever a token rotation occurs. -/
def refreshCredentials (creds : OAuthCredentials) (session : Option Session := none)
    (onTokenRefreshed : Option TokenRefreshCallback := none)
    (tokenUrlOverride : Option String := none) :
    ExceptT LLMError IO OAuthCredentials := do
  let (refreshed, didRotate) ← match creds.source, creds.source >>= CredentialSource.filePath? with
    | some src, some path =>
      let res ← liftM <| Auth.withFileLock path do
        let now ← Auth.nowMs
        if let some diskCreds ← loadFromSource? src then
          if !diskCreds.needsRefresh now 300000 && diskCreds.accessToken != creds.accessToken then
            return Except.ok (diskCreds, false)
          let r ← ExceptT.run (refreshCredentialsUnlocked diskCreds session tokenUrlOverride)
          return r.map (·, true)
        let r ← ExceptT.run (refreshCredentialsUnlocked creds session tokenUrlOverride)
        return r.map (·, true)
      match res with
      | .ok pair   => pure pair
      | .error err => throw err
    | _, _ =>
      let r ← refreshCredentialsUnlocked creds session tokenUrlOverride
      pure (r, true)
  if didRotate then
    if let some cb := onTokenRefreshed then
      liftM (cb (.openaiOAuth refreshed))
  return refreshed

/-- Discover OpenAI subscription OAuth credentials from local stores and refresh if expiring within 5 minutes. -/
def loadAndEnsureFresh (requestedAccount : Option String := none) (session : Option Session := none)
    (onTokenRefreshed : Option TokenRefreshCallback := none) :
    ExceptT LLMError IO OAuthCredentials := do
  let candidates ← liftM <| do
    let c1 ← loadFromJcodeFile requestedAccount
    let c2 ← if requestedAccount.isNone then loadFromCodexCliFile else pure none
    let c3 ← if requestedAccount.isNone then loadFromOpenCodeFile else pure none
    return [c1, c2, c3].filterMap id
  let now ← liftM Auth.nowMs
  let freshCandidate := candidates.find? (fun c => !c.needsRefresh now 300000)
  match freshCandidate with
  | some c => return c
  | none =>
    let some first := candidates.head?
      | throw (.auth .missingApiKey "No OpenAI/Codex OAuth subscription credentials found in ~/.jcode/openai-auth.json or ~/.codex/auth.json")
    refreshCredentials first session onTokenRefreshed

end Leanllm.Auth.OpenAI
