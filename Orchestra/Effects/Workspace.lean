import Orchestra.Repo

/-!
# A task's workspace, as a capability

`MonadWorkspace m` is the right to make and remove the directories a task works in, under
`<data>/repos` and `<data>/workspaces`: the clone of its repository (the cache clone, a pooled
slot, or a checkout of its own), the copy of the default branch's `.orchestra/` its configuration
and hooks are read from, a scratch directory, and a workspace for a task without a repository. It
is what `TaskRunner` asks of `Repo` before it opens the sandbox, one operation per `Repo` entry
point, so the order it calls them in and what it does when one fails become generic code a fake
can watch.

The `IO` instance is those `Repo` functions, unchanged: the clone, the slots, the reset, the
hardening and the scripts' snapshot stay in `Repo`, where they are tested against the real git
(`RepoHardeningTest`, `CheckoutTest`). What lies in a tree once it is made is `MonadGit`'s
(`Orchestra.Effects.Git`).

A token argument is the one each git runs with (`Repo.tokenEnv`): `none` the daemon's own
environment, `some ""` anonymous, anything else a GitHub token for this call only. `token` is
presented to the upstream; `forkToken`, where there is one, to the fork when it is cloned.
-/

namespace Orchestra

/-- Making and removing a task's directories. -/
class MonadWorkspace (m : Type → Type) where
  /-- The cache clone of `fork`, made if there is none and brought up to date with `upstream`'s
      default branch (`Repo.ensureCloned`). -/
  ensureCloned : (fork upstream : Repository) → (interactive : Bool) → (token : Option String) →
    (forkToken : Option String) → m System.FilePath
  /-- Pooled slot `assign.slot` of `fork`, reset to `upstream`'s default branch unless it is kept
      for `assign.resumeFrom` (`Repo.ensureSlot`). -/
  ensureSlot : (fork upstream : Repository) → (assign : Repo.SlotAssignment) →
    (token forkToken : Option String) → m System.FilePath
  /-- A fresh checkout of `fork` for task `taskId` alone, on `upstream`'s default branch
      (`Repo.ensureTaskCheckout`). -/
  ensureTaskCheckout : (fork upstream : Repository) → (taskId : String) →
    (token forkToken : Option String) → m System.FilePath
  /-- Task `taskId`'s checkout at `spec`'s commit, from a repository only the daemon touches, and
      its configuration copy: the tree (not built when `buildTree` is off) and the directory the
      configuration is read from (`Repo.prepareCheckout`). -/
  prepareCheckout : (fork upstream : Repository) → (taskId : String) → (spec : CheckoutSpec) →
    (token : Option String) → (buildTree : Bool) → m (System.FilePath × System.FilePath)
  /-- Copy `upstream`'s default branch's `.orchestra/` for task `taskId`, working in `tree`, into
      its configuration directory, and return that directory (`Repo.prepareScripts`). -/
  prepareScripts : (fork upstream : Repository) → (taskId : String) → (tree : System.FilePath) →
    (token : Option String) → m System.FilePath
  /-- Where task `taskId`'s configuration copy is (`Repo.checkoutConfigPath`); not made. -/
  checkoutConfigPath : (fork : Repository) → (taskId : String) → m System.FilePath
  /-- Task `taskId`'s scratch directory, made if it is not there (`Repo.checkoutTmpPath`). -/
  ensureCheckoutTmp : (fork : Repository) → (taskId : String) → m System.FilePath
  /-- Where build output carried between a repository's task chains is kept (`Repo.seedPath`). -/
  seedPath : (fork : Repository) → m System.FilePath
  /-- The object store a per-task checkout of `fork` borrows, by its real path
      (`Repo.cacheObjectsDir`). -/
  cacheObjectsDir : (fork : Repository) → m System.FilePath
  /-- An empty workspace of task `taskId`'s own, for a task without a repository. -/
  ensureTaskWorkspace : (taskId : String) → m System.FilePath
  /-- Pooled workspace slot `assign.slot`, for a task without a repository (`Repo.ensureWorkspace`). -/
  ensureWorkspace : (assign : Repo.SlotAssignment) → m System.FilePath
  /-- The one workspace outside the queue, for a task without a repository, kept for
      `resumeFrom` when it is the occupant (`Repo.ensureAdhocWorkspace`). -/
  ensureAdhocWorkspace : (occupant resumeFrom : Option String) → m System.FilePath
  /-- Who the tree in slot `slot` was last prepared for (`Repo.poolOccupant`). -/
  poolOccupant : (fork : Option Repository) → (slot : Nat) → m (Option String)
  /-- Whether `path` is there. -/
  workspacePathExists : (path : System.FilePath) → m Bool
  /-- The text of the file at `path` on the daemon's side (a configuration copy, a marker), or `none`
      when there is no file there. -/
  readWorkspaceFile : (path : System.FilePath) → m (Option String)
  /-- Write `content` to the file at `path` on the daemon's side, replacing it whole
      (`Utils.writeFileReplacing`). -/
  writeWorkspaceFile : (path : System.FilePath) → (content : String) → m Unit
  /-- Remove `path` and everything below it, saying so rather than throwing when it cannot be
      (`Repo.removeTaskDir`). -/
  removeTaskDir : (path : System.FilePath) → m Unit
  /-- Remove everything task `taskId`'s checkout left: tree, source, configuration copy, scratch
      directory (`Repo.removeCheckoutDirs`). -/
  removeCheckoutDirs : (fork : Repository) → (taskId : String) → m Unit

export MonadWorkspace (ensureCloned ensureSlot ensureTaskCheckout prepareCheckout prepareScripts
  checkoutConfigPath ensureCheckoutTmp seedPath cacheObjectsDir ensureTaskWorkspace ensureWorkspace
  ensureAdhocWorkspace poolOccupant workspacePathExists readWorkspaceFile writeWorkspaceFile
  removeTaskDir removeCheckoutDirs)

instance : MonadWorkspace IO where
  ensureCloned fork upstream interactive token forkToken :=
    Repo.ensureCloned fork upstream interactive token forkToken
  ensureSlot fork upstream assign token forkToken := Repo.ensureSlot fork upstream assign token forkToken
  ensureTaskCheckout fork upstream taskId token forkToken :=
    Repo.ensureTaskCheckout fork upstream taskId token forkToken
  prepareCheckout fork upstream taskId spec token buildTree :=
    Repo.prepareCheckout fork upstream taskId spec token (buildTree := buildTree)
  prepareScripts fork upstream taskId tree token := Repo.prepareScripts fork upstream taskId tree token
  checkoutConfigPath := Repo.checkoutConfigPath
  ensureCheckoutTmp fork taskId := do
    let p ← Repo.checkoutTmpPath fork taskId
    IO.FS.createDirAll p
    return p
  seedPath := Repo.seedPath
  cacheObjectsDir := Repo.cacheObjectsDir
  ensureTaskWorkspace taskId := Repo.ensureTaskWorkspace taskId
  ensureWorkspace assign := Repo.ensureWorkspace assign
  ensureAdhocWorkspace occupant resumeFrom := Repo.ensureAdhocWorkspace occupant resumeFrom
  poolOccupant := Repo.poolOccupant
  workspacePathExists path := path.pathExists
  readWorkspaceFile path := do
    if ← path.isDir then return none
    if ← path.pathExists then return some (← IO.FS.readFile path) else return none
  writeWorkspaceFile := Utils.writeFileReplacing
  removeTaskDir := Repo.removeTaskDir
  removeCheckoutDirs := Repo.removeCheckoutDirs

instance (priority := low) (m n) [MonadLift m n] [MonadWorkspace m] : MonadWorkspace n where
  ensureCloned fork upstream interactive token forkToken :=
    liftM (ensureCloned fork upstream interactive token forkToken : m System.FilePath)
  ensureSlot fork upstream assign token forkToken :=
    liftM (ensureSlot fork upstream assign token forkToken : m _)
  ensureTaskCheckout fork upstream taskId token forkToken :=
    liftM (ensureTaskCheckout fork upstream taskId token forkToken : m System.FilePath)
  prepareCheckout fork upstream taskId spec token buildTree :=
    liftM (prepareCheckout fork upstream taskId spec token buildTree : m _)
  prepareScripts fork upstream taskId tree token :=
    liftM (prepareScripts fork upstream taskId tree token : m System.FilePath)
  checkoutConfigPath fork taskId := liftM (checkoutConfigPath fork taskId : m System.FilePath)
  ensureCheckoutTmp fork taskId := liftM (ensureCheckoutTmp fork taskId : m System.FilePath)
  seedPath fork := liftM (seedPath fork : m System.FilePath)
  cacheObjectsDir fork := liftM (cacheObjectsDir fork : m System.FilePath)
  ensureTaskWorkspace taskId := liftM (ensureTaskWorkspace taskId : m System.FilePath)
  ensureWorkspace assign := liftM (ensureWorkspace assign : m System.FilePath)
  ensureAdhocWorkspace occupant resumeFrom :=
    liftM (ensureAdhocWorkspace occupant resumeFrom : m System.FilePath)
  poolOccupant fork slot := liftM (poolOccupant fork slot : m (Option String))
  workspacePathExists path := liftM (workspacePathExists path : m Bool)
  readWorkspaceFile path := liftM (readWorkspaceFile path : m (Option String))
  writeWorkspaceFile path content := liftM (writeWorkspaceFile path content : m Unit)
  removeTaskDir path := liftM (removeTaskDir path : m Unit)
  removeCheckoutDirs fork taskId := liftM (removeCheckoutDirs fork taskId : m Unit)

end Orchestra
