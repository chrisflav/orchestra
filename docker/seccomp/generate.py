#!/usr/bin/env python3
"""Generate user-namespaces.json: the container runtime's default seccomp profile, resolved for a
container with no capabilities, plus what an unprivileged user namespace sandbox (`bwrap`) needs.

    python3 -I docker/seccomp/generate.py > docker/seccomp/user-namespaces.json

The input is Docker's default profile (https://github.com/moby/profiles, seccomp/default.json),
which containerd's built-in `RuntimeDefault` matches, vendored as moby-default.json at commit
UPSTREAM_COMMIT. The script refuses any other input (checked by SHA-256), so the committed profile
always says which upstream it came from, and OrchestraTest checks it is this script's output. To
move to a newer upstream:

    gh api "repos/moby/profiles/contents/seccomp/default.json?ref=<commit>" \
      -H "Accept: application/vnd.github.raw" > docker/seccomp/moby-default.json

then update UPSTREAM_COMMIT, UPSTREAM_DATE and UPSTREAM_SHA256, regenerate, and read the diff. It is a *template*: rules carry `includes`
and `excludes` by capability and architecture, which Docker and containerd resolve before handing
the filter to runc. A `Localhost` profile is not resolved by anyone -- the kubelet passes the file
to the runtime as an OCI `LinuxSeccomp`, which has no such keys and would silently ignore them,
allowing every capability-gated rule (`mount`, `bpf`, `setns`, ...) unconditionally. So this
resolves the template the way the runtime would for a task pod: no capabilities at all (orchestra
drops every one), on amd64 or arm64.

The additions are the narrowest set a non-setuid `bwrap` needs; see ADDITIONS and
docs/kubernetes.md ("A seccomp profile that allows user namespaces").
"""
import hashlib
import json
import os
import sys

UPSTREAM_COMMIT = "9ee3204f0d0cfa19ca2c6a7b0fcf5a2b353954ae"
UPSTREAM_DATE = "2026-11-10"
UPSTREAM_SHA256 = "3320527d4568265ac97a077609b1bfd4cfd0d789eeb9239b7e094b1526675406"
DEFAULT_INPUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "moby-default.json")

# The native architectures the profile is for, and the compat ones each brings (`archMap`).
NATIVE = ["SCMP_ARCH_X86_64", "SCMP_ARCH_AARCH64"]
# Docker's names for them in `includes.arches` / `excludes.arches`.
ARCH_NAMES = {"amd64", "x86", "x32", "arm64", "arm"}

CLONE_NEWUSER = 0x10000000

ADDITIONS = [
    {
        "names": ["clone"],
        "action": "SCMP_ACT_ALLOW",
        "args": [{"index": 0, "value": CLONE_NEWUSER, "valueTwo": CLONE_NEWUSER,
                  "op": "SCMP_CMP_MASKED_EQ"}],
        "comment": "orchestra: clone() that creates a user namespace, with whatever other "
                   "namespaces it creates inside it. The default allows clone() only with no "
                   "namespace flags. Without CAP_SYS_ADMIN the kernel allows the other namespace "
                   "flags only together with CLONE_NEWUSER, so nothing else is opened up.",
    },
    {
        "names": ["unshare"],
        "action": "SCMP_ACT_ALLOW",
        "args": [{"index": 0, "value": CLONE_NEWUSER, "valueTwo": CLONE_NEWUSER,
                  "op": "SCMP_CMP_MASKED_EQ"}],
        "comment": "orchestra: unshare() that creates a user namespace (bwrap re-unshares one "
                   "to map its uid 1:1 inside the sandbox).",
    },
    {
        "names": ["mount", "umount2", "pivot_root", "mount_setattr"],
        "action": "SCMP_ACT_ALLOW",
        "comment": "orchestra: building the sandbox's root inside the new mount namespace. The "
                   "kernel allows these only with CAP_SYS_ADMIN over the mount namespace, which a "
                   "capability-less container has only inside a user namespace it created. "
                   "mount_setattr is how a bwrap built with -Dassume_kernel >= 5.12 makes a bind "
                   "mount read-only; built without it, bwrap falls back to mount().",
    },
    {
        "names": ["sethostname", "setdomainname"],
        "action": "SCMP_ACT_ALLOW",
        "comment": "orchestra: bwrap --hostname. The kernel allows these only with CAP_SYS_ADMIN "
                   "over the UTS namespace, which a capability-less container has only in one "
                   "made inside a user namespace it created.",
    },
]


def applies(rule):
    inc, exc = rule.get("includes", {}), rule.get("excludes", {})
    # No capabilities: a rule that needs one never applies, one excluded by one always does.
    if inc.get("caps"):
        return False
    if inc.get("arches") and not ARCH_NAMES & set(inc["arches"]):
        return False
    if exc.get("arches") and ARCH_NAMES <= set(exc["arches"]):
        return False
    # `minKernel` (4.8 for ptrace) is older than any kernel k3s supports.
    return True


def main(path):
    with open(path, "rb") as f:
        raw = f.read()
    digest = hashlib.sha256(raw).hexdigest()
    if digest != UPSTREAM_SHA256:
        sys.exit(f"{path} is not moby/profiles seccomp/default.json at {UPSTREAM_COMMIT} "
                 f"(sha256 {digest}, expected {UPSTREAM_SHA256}); see the docstring for how "
                 "to move to a newer upstream")
    template = json.loads(raw)
    arches = []
    for entry in template["archMap"]:
        if entry["architecture"] in NATIVE:
            arches += [entry["architecture"]] + entry.get("subArchitectures", [])
    syscalls = []
    for rule in template["syscalls"]:
        if not applies(rule):
            continue
        out = {k: v for k, v in rule.items() if k in ("names", "action", "errnoRet", "args")}
        # Resolved for a container without CAP_SYS_ADMIN, the `clone3` rule is ENOSYS: glibc and
        # musl fall back to clone(), whose flags the filter can see (clone3's are behind a
        # pointer). That stays, and is why ADDITIONS has no clone3 rule.
        syscalls.append(out)
    syscalls += ADDITIONS
    profile = {
        "comment": "orchestra: the container runtime's default seccomp profile for a container "
                   "with no capabilities (amd64, arm64), plus unprivileged user namespaces for "
                   "bwrap. Generated by docker/seccomp/generate.py from moby/profiles "
                   f"seccomp/default.json at {UPSTREAM_COMMIT[:12]} ({UPSTREAM_DATE}); see "
                   "docs/kubernetes.md.",
        "defaultAction": template["defaultAction"],
        "defaultErrnoRet": template.get("defaultErrnoRet", 1),
        "architectures": arches,
        "syscalls": syscalls,
    }
    json.dump(profile, sys.stdout, indent=1)
    sys.stdout.write("\n")


if __name__ == "__main__":
    if len(sys.argv) > 2:
        sys.exit("usage: generate.py [moby-default.json]")
    main(sys.argv[1] if len(sys.argv) == 2 else DEFAULT_INPUT)
