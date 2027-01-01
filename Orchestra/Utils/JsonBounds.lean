/-!
# Bounds on the number literals of a JSON request body

`Lean.Json.parse` expands a literal such as `1e1000000000` into an arbitrary-precision integer,
so a body of a few bytes can cost far more than its size suggests. `checkNumbers` is a cheap
single pass over the text, run before a body is parsed, that refuses literals with an oversized
exponent or too many digits. Strings are skipped, so prose in a prompt is never mistaken for a
number.
-/

namespace Orchestra.Utils.JsonBounds

/-- The largest exponent magnitude a number literal may carry. -/
def maxExponent : Nat := 400

/-- The most digits a number literal may carry (mantissa, before the exponent). -/
def maxDigits : Nat := 1000

private def isDigit (b : UInt8) : Bool := 48 ≤ b && b ≤ 57

/-- `none` when every number literal in `body` is within bounds, otherwise why not. Total, and
    linear in the size of `body`. -/
def checkNumbers (body : String) : Option String := Id.run do
  let bytes := body.toUTF8
  let n := bytes.size
  let mut i := 0
  while i < n do
    let b := bytes[i]!
    if b == 34 then
      -- A string: skip to the closing quote, honouring backslash escapes.
      i := i + 1
      while i < n && bytes[i]! != 34 do
        i := if bytes[i]! == 92 then i + 2 else i + 1
      i := i + 1
    else if isDigit b || b == 45 then
      -- A number: mantissa digits, then an optional exponent.
      let mut digits := 0
      while i < n && (isDigit bytes[i]! || bytes[i]! == 45 || bytes[i]! == 46) do
        if isDigit bytes[i]! then digits := digits + 1
        i := i + 1
      if digits > maxDigits then return some "a number has too many digits"
      if i < n && (bytes[i]! == 101 || bytes[i]! == 69) then
        i := i + 1
        if i < n && (bytes[i]! == 43 || bytes[i]! == 45) then i := i + 1
        let mut exp := 0
        while i < n && isDigit bytes[i]! do
          -- Capped as it grows, so the value stays small however many digits follow.
          exp := min (exp * 10 + (bytes[i]!.toNat - 48)) (maxExponent + 1)
          i := i + 1
        if exp > maxExponent then return some "a number has too large an exponent"
    else
      i := i + 1
  return none

end Orchestra.Utils.JsonBounds
