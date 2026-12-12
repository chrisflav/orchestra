/-!
Reading a byte range of a file, without reading what comes before it: Lean's file handles cannot
seek, and a log that grew is read only from where the last read stopped (`TaskLog.load`).
-/

namespace Orchestra.Utils.FileRange

@[extern "lean_orchestra_read_range"]
private opaque readRangeImpl (path : @& String) (offset len : UInt64) : IO ByteArray

/-- Up to `len` bytes of the file at `path` from byte `offset`; fewer when the file ends first. -/
def read (path : System.FilePath) (offset len : Nat) : IO ByteArray :=
  readRangeImpl path.toString offset.toUInt64 len.toUInt64

end Orchestra.Utils.FileRange
