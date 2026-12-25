import OrchestraTest.TestM
import Orchestra.Utils.UnixSocket

open Orchestra
open Orchestra.Utils.UnixSocket

/-- A line large enough that its string is a separate mapping arrives whole. `sendLine` used to
    release the string before writing it, so a line this size was unmapped under the write and
    failed with "Bad address", and smaller ones were read out of freed memory. -/
@[test]
def sendLine_largeLineArrivesWhole : Test := do
  let dir ← IO.FS.createTempDir
  try
    let path := dir / "s.sock"
    let server ← Server.listen path
    let line := String.ofList (List.replicate (4 * 1024 * 1024) 'x')
    let reader ← IO.asTask (prio := .dedicated) do
      let c ← server.accept
      let got ← c.recvLine
      c.close
      return got
    let c ← Connection.connect path
    c.sendLine (line ++ "")
    c.close
    let got ← IO.ofExcept reader.get
    server.close
    TestM.assertEqual got.length line.length (msg := "the whole line arrives")
  finally
    IO.FS.removeDirAll dir
