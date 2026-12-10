/-!
# The size of one prompt argument

Every backend passes its prompts to its CLI as command-line arguments, so each is bounded by
`execve`'s per-argument limit. Kept apart from `Orchestra.Sandbox`, which enforces it on every
launch, so that a backend that builds one argument out of several prompts can hold the result to
the same ceiling.
-/

namespace Orchestra.Sandbox

/-- Byte ceiling for each prompt every backend passes to its CLI as a single argument: the task
    prompt and the appended system prompt.

    `execve` rejects any single argument longer than `MAX_ARG_STRLEN` — 32 pages, so 131072
    bytes on every architecture orchestra runs on — with `E2BIG`. The failure lands in the
    forked child, which can only report it as a bare `could not execute external process
    'landrun'` and exit 255: nothing names the prompt, and the task then burns its whole retry
    budget failing the same way. The margin below the hard limit is for the rest of the command
    line, which is bounded (flags, paths, one env var per name) but not free.

    The ceiling is per argument, not shared between the two: the *combined* size of a command
    line is governed by a separate and far larger limit (`ARG_MAX`, a couple of megabytes),
    which two arguments of this size come nowhere near. A backend that joins the two into one
    argument has to hold the join to the ceiling itself, as `AgentDef.agyPromptArg` does. -/
def maxPromptBytes : Nat := 120000

/-- Appended to a prompt that had to be cut, so the agent is told rather than left to infer it
    from a sentence ending mid-word. Counted against the budget, not added on top of it. -/
def promptTruncationNotice : String :=
  "\n\n[Truncated by orchestra: this prompt exceeded the maximum length a single command-line \
argument can carry, so everything past this point was cut from the end. What you can see above \
is complete and unmodified.]"

/-- `s` cut to at most `limit` UTF-8 bytes, with `promptTruncationNotice` appended; empty when
    not even the notice fits.

    Cuts on a character boundary rather than a byte one: a prompt carrying an issue thread is
    full of non-ASCII, and half a code point would leave the agent's CLI to reject the argument
    as invalid UTF-8 instead — trading one opaque launch failure for another. -/
def truncatePrompt (s : String) (limit : Nat := maxPromptBytes) : String :=
  if s.utf8ByteSize ≤ limit then s
  else if limit < promptTruncationNotice.utf8ByteSize then ""
  else Id.run do
    let budget := limit - promptTruncationNotice.utf8ByteSize
    let mut out   := ""
    let mut used  := 0
    for c in s.toList do
      let width := c.utf8Size
      if used + width > budget then break
      out  := out.push c
      used := used + width
    return out ++ promptTruncationNotice

end Orchestra.Sandbox
