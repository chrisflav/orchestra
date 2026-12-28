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
    -- An operator's own file is moved aside, never read, and moved back.
    IO.FS.writeFile (mcpPath home) "{\"mine\":true}"
    let some backup ← piInstallMcpConfig home "{\"run\":2}"
      | throw (IO.userError "an existing file has a backup")
    TestM.assert (backup.startsWith piMcpBackupPrefix) "the backup is named by the prefix"
    TestM.assertEqual (← IO.FS.readFile (home / ".pi" / "agent" / backup)) "{\"mine\":true}"
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"run\":2}"
    piRestoreMcpConfig home backup
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"mine\":true}"
    TestM.assert (!(← (home / ".pi" / "agent" / backup).pathExists)) "the backup is gone"
    -- A backup the agent removed during the run: nothing is deleted, the run's file stays.
    let some gone ← piInstallMcpConfig home "{\"run\":3}"
      | throw (IO.userError "an existing file has a backup")
    IO.FS.removeFile (home / ".pi" / "agent" / gone)
    piRestoreMcpConfig home gone
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{\"run\":3}"
      (msg := "a failed restore removes nothing")
    IO.FS.writeFile (mcpPath home) "{\"mine\":true}"
    -- A backup name that is not one of ours is not renamed from.
    IO.FS.writeFile (home / ".pi" / "agent" / "other") "other"
    piRestoreMcpConfig home "other"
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
    -- A link at the file: moved aside as it is, never read nor written through, and put back.
    run "ln" #["-s", (outside / "victim").toString, (mcpPath home).toString]
    let some backup ← piInstallMcpConfig home "{}"
      | throw (IO.userError "a link at the file is backed up")
    TestM.assertEqual (← IO.FS.readFile (outside / "victim")) "untouched"
    TestM.assertEqual (← IO.FS.readFile (mcpPath home)) "{}"
    piRestoreMcpConfig home backup
    TestM.assertEqual (← IO.FS.readFile (outside / "victim")) "untouched"
    let md ← (mcpPath home).symlinkMetadata
    TestM.assert (md.type == .symlink) "the link itself is put back"
    -- A link left at the file during the run is removed, not its target.
    IO.FS.removeFile (mcpPath home)
    run "ln" #["-s", (outside / "victim").toString, (mcpPath home).toString]
    piRestoreMcpConfig home ""
    TestM.assertEqual (← IO.FS.readFile (outside / "victim")) "untouched"
    TestM.assert (!(← (mcpPath home).pathExists)) "the link is removed"
    -- A link at the directory: refused, and nothing reaches the other side.
    IO.FS.removeDirAll (home / ".pi" / "agent")
    IO.FS.writeFile (outside / "mcp.json") "theirs"
    run "ln" #["-s", outside.toString, (home / ".pi" / "agent").toString]
    let agentMsg ← try
        let _ ← piInstallMcpConfig home "{}"
        pure ""
      catch e => pure (toString e)
    TestM.assert ((agentMsg.splitOn s!"{home / ".pi" / "agent"} is a symbolic link").length > 1)
      s!"a linked ~/.pi/agent is not written under, and the message names it: {agentMsg}"
    piRestoreMcpConfig home ""
    TestM.assertEqual (← IO.FS.readFile (outside / "mcp.json")) "theirs"
      (msg := "nor removed from")
    -- A linked `~/.pi` is refused with a message that names it.
    -- Unlinked one by one: `removeDirAll` would follow the link into `outside`.
    IO.FS.removeFile (home / ".pi" / "agent")
    IO.FS.removeDir (home / ".pi")
    run "ln" #["-s", outside.toString, (home / ".pi").toString]
    let msg ← try
        let _ ← piInstallMcpConfig home "{}"
        pure ""
      catch e => pure (toString e)
    TestM.assert ((msg.splitOn "is a symbolic link").length > 1) s!"names the link: {msg}"
    TestM.assertEqual (← IO.FS.readFile (outside / "mcp.json")) "theirs"
    IO.FS.removeFile (home / ".pi")
  finally
    IO.FS.removeDirAll home
    IO.FS.removeDirAll outside

end OrchestraTest.PiMcpConfig
