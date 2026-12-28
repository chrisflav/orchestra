import OrchestraTest.TestM
import Orchestra

/-! pi's MCP configuration lives at a fixed path in a home the agent can write, so the daemon's
install and restore must not go through a symbolic link the agent put there. -/

open Orchestra
open Orchestra.AgentDef

namespace OrchestraTest.PiMcpConfig

private def run (cmd : String) (args : Array String) : IO Unit := do
  let _ ← IO.Process.output { cmd, args }

private def mcpPath (home : System.FilePath) : System.FilePath := home / piMcpConfigRel

@[test]
def piMcpConfig_installsAndRestores : Test := do
  let home ← IO.FS.createTempDir
  try
    -- Nothing there before: nothing to restore, and the file goes away again.
    TestM.assertEqual (← piInstallMcpConfig home "{\"run\":1}") none
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"run\":1}"
    piRestoreMcpConfig home ""
    TestM.assert (!(← (mcpPath home).pathExists)) "the file it wrote is removed"
    -- An operator's own file is kept and put back.
    IO.FS.writeFile (mcpPath home) "{\"mine\":true}"
    TestM.assertEqual (← piInstallMcpConfig home "{\"run\":2}") (some "{\"mine\":true}")
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"run\":2}"
    piRestoreMcpConfig home "{\"mine\":true}"
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"mine\":true}"
  finally
    IO.FS.removeDirAll home

@[test]
def piMcpConfig_followsNoLink : Test := do
  let home ← IO.FS.createTempDir
  let outside ← IO.FS.createTempDir
  try
    IO.FS.createDirAll (home / ".pi" / "agent")
    IO.FS.writeFile (outside / "victim") "untouched"
    -- A link at the file: not read as the backup, not written through, on install or restore.
    run "ln" #["-s", (outside / "victim").toString, (mcpPath home).toString]
    TestM.assertEqual (← piInstallMcpConfig home "{}") none (msg := "a link is no backup")
    TestM.assertEqual (← IO.FS.readFile (outside / "victim")) "untouched"
    IO.FS.removeFile (mcpPath home)
    run "ln" #["-s", (outside / "victim").toString, (mcpPath home).toString]
    piRestoreMcpConfig home "{\"restored\":true}"
    TestM.assertEqual (← IO.FS.readFile (outside / "victim")) "untouched"
      (msg := "the restore replaces the link")
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"restored\":true}"
    -- A link at the directory: refused, and nothing reaches the other side.
    IO.FS.removeDirAll (home / ".pi" / "agent")
    IO.FS.writeFile (outside / "mcp.json") "theirs"
    run "ln" #["-s", outside.toString, (home / ".pi" / "agent").toString]
    let refused ← try
        let _ ← piInstallMcpConfig home "{}"
        pure false
      catch _ => pure true
    TestM.assert refused "a linked ~/.pi/agent is not written under"
    piRestoreMcpConfig home ""
    TestM.assertEqual (← IO.FS.readFile (outside / "mcp.json")) "theirs"
      (msg := "nor removed from")
  finally
    IO.FS.removeDirAll home
    IO.FS.removeDirAll outside

end OrchestraTest.PiMcpConfig
