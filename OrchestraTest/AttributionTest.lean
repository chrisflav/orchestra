import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson)
open Orchestra

/-!
# Attribution

The banner an agent appends to the pull requests it opens travels as the backend's own attribution
setting — for Claude Code, `attribution` in `--settings` — because under kleis the agent opens its
pull requests itself and orchestra has no step on that path to add it.
-/

namespace OrchestraTest.Attribution

private def settingsOf (args : Array String) : Option Json := do
  let i ← args.findIdx? (· == "--settings")
  (Json.parse (← args[i+1]?)).toOption

@[test]
def defaultIsOnAndTemplated : Test := do
  let some a := ({} : AttributionConfig).render "claude" (some "claude-opus-5-5") "t-42"
    | TestM.fail "attribution is on by default"
  TestM.assert (a.pr.contains "[orchestra](https://github.com/chrisflav/orchestra/)")
    "names orchestra"
  TestM.assert (a.pr.contains "claude") "names the backend"
  TestM.assert (a.pr.contains "claude-opus-5-5") "names the model"
  TestM.assert (a.pr.contains "t-42") "names the task"
  TestM.assert (!a.pr.contains "{") "no placeholder left"
  TestM.assertEqual a.commit none (msg := "the commit trailer is left to the backend")

@[test]
def renderWithoutAModelSaysSo : Test := do
  let some a := ({} : AttributionConfig).render "vibe" none "t"
    | TestM.fail "on by default"
  TestM.assert (a.pr.contains "default model") "an unnamed model is the backend's default"

@[test]
def configOverridesTextAndCanTurnItOff : Test := do
  let j := Json.parse r#"{"pr": "by {backend}/{model} for {task_id}", "commit": "via {backend}"}"#
    |>.toOption.getD .null
  match (FromJson.fromJson? j : Except String AttributionConfig) with
  | .error e => TestM.fail e
  | .ok cfg =>
    TestM.assertEqual (cfg.render "pi" (some "m") "t1")
      (some { pr := "by pi/m for t1", commit := some "via pi" }) (msg := "both texts templated")
  let off := Json.parse r#"{"enabled": false}"# |>.toOption.getD .null
  match (FromJson.fromJson? off : Except String AttributionConfig) with
  | .error e => TestM.fail e
  | .ok cfg => TestM.assertEqual (cfg.render "claude" none "t") none (msg := "disabled")

@[test]
def claudeSettingsCarryTheAttribution : Test := do
  let some args := AgentDef.claude.attributionArgs { pr := "PR banner", commit := some "trailer" }
    | TestM.fail "claude supports attribution"
  let some s := settingsOf args | TestM.fail "a --settings JSON argument"
  let attr := s.getObjVal? "attribution" |>.toOption
  TestM.assertEqual (attr.bind (·.getObjValAs? String "pr" |>.toOption)) (some "PR banner")
    (msg := "pr text")
  TestM.assertEqual (attr.bind (·.getObjValAs? String "commit" |>.toOption)) (some "trailer")
    (msg := "commit text")

@[test]
def claudeLeavesAnUnsetCommitToTheCli : Test := do
  let some args := AgentDef.claude.attributionArgs { pr := "PR banner" }
    | TestM.fail "claude supports attribution"
  let some s := settingsOf args | TestM.fail "a --settings JSON argument"
  let attr := s.getObjVal? "attribution" |>.toOption
  TestM.assert (attr.bind (·.getObjVal? "commit" |>.toOption)).isNone
    "no commit key, so the CLI's own trailer stays"

@[test]
def otherBackendsDeclineCleanly : Test := do
  for (name, agent) in [("vibe", AgentDef.vibe), ("opencode", AgentDef.opencode),
                        ("pi", AgentDef.pi), ("agy", AgentDef.agy)] do
    TestM.assert (agent.attributionArgs { pr := "x" } |>.isNone) s!"{name} has no attribution setting"

@[test]
def goalAndAttributionShareOneSettingsArgument : Test := do
  let some goal := AgentDef.claude.goalArgs "done"
    | TestM.fail "claude supports goals"
  let some attr := AgentDef.claude.attributionArgs { pr := "banner" }
    | TestM.fail "claude supports attribution"
  let merged := Sandbox.mergeSettingsArgs (goal ++ #["--thinking-display", "summarized"] ++ attr)
  TestM.assertEqual (merged.filter (· == "--settings")).size 1 (msg := "one --settings")
  TestM.assertEqual merged[0]? (some "--settings") (msg := "at the place of the first")
  TestM.assert (merged.contains "--thinking-display" && merged.contains "summarized")
    "other args kept"
  let some s := settingsOf merged | TestM.fail "the merged value is JSON"
  TestM.assert (s.getObjVal? "hooks" |>.toOption).isSome "the goal's Stop hook survives"
  TestM.assert (s.getObjVal? "attribution" |>.toOption).isSome "and so does the attribution"

@[test]
def mergeLeavesArgsWithoutSettingsAlone : Test := do
  let args := #["--model", "m", "--settings", "/path/to/file.json"]
  TestM.assertEqual (Sandbox.mergeSettingsArgs args) args (msg := "a settings path is not touched")

@[test]
def appConfigReadsTheBlock : Test := do
  let base := r#"{"github_app": {"app_id": 1, "private_key_path": "k"}"#
  let some dflt := (Json.parse (base ++ "}")).toOption | TestM.fail "json"
  match (FromJson.fromJson? dflt : Except String AppConfig) with
  | .error e => TestM.fail e
  | .ok cfg => TestM.assert cfg.attribution.enabled "on when the block is absent"
  let some off := (Json.parse (base ++ r#", "attribution": {"enabled": false}}"#)).toOption
    | TestM.fail "json"
  match (FromJson.fromJson? off : Except String AppConfig) with
  | .error e => TestM.fail e
  | .ok cfg => TestM.assert (!cfg.attribution.enabled) "turned off by the block"

end OrchestraTest.Attribution
