/-!
Reading a byte range of a file, without reading what comes before it: Lean's file handles cannot
seek, and a log that grew is read only from where the last read stopped (`TaskLog.load`). And
reading where a link points (`readLink`) and putting what was written on disk (`fsync`), which Lean
has no functions for either.
-/

namespace Orchestra.Utils.FileRange

@[extern "lean_orchestra_read_range"]
private opaque readRangeImpl (path : @& String) (offset len : UInt64) : IO ByteArray

/-- Up to `len` bytes of the file at `path` from byte `offset`; fewer when the file ends first. -/
def read (path : System.FilePath) (offset len : Nat) : IO ByteArray :=
  readRangeImpl path.toString offset.toUInt64 len.toUInt64

@[extern "lean_orchestra_read_link"]
private opaque readLinkImpl (path : @& String) : IO String

/-- What the link at `path` points to, as written in it: one step, not resolved any further. -/
def readLink (path : System.FilePath) : IO System.FilePath :=
  return System.FilePath.mk (← readLinkImpl path.toString)

@[extern "lean_orchestra_fsync_path"]
private opaque fsyncImpl (path : @& String) : IO Unit

/-- What was written to the file or directory at `path` put on disk (`fsync`), not left in the
    kernel's cache: for a directory, the entries created and renamed in it. -/
def fsync (path : System.FilePath) : IO Unit :=
  fsyncImpl path.toString

end Orchestra.Utils.FileRange
