#!/usr/bin/env bash
# check.sh WRAPPER [PATH]: tries the installed wrapper on this machine, as the daemon's user. It makes
# a home directory with a made-up secret and a checkout in a temporary folder, and lets a script try
# what it must not be able to do. Needs python3, for the network, and a TMPDIR that allows programs.
#
# PATH is the one the daemon was started with. With it, this also checks that the daemon's `bash` is
# the wrapper; without it, the wrapper's directory is put in front of this shell's PATH.
set -u
wrapper=$(realpath "${1:?usage: check.sh WRAPPER}")
daemon_path=${2:-}
dir=$(mktemp -d); failed=0
secret=made-up-secret
other_program() { SECRET=$secret sleep 300 & other=$!; } # what a script must not read or stop
other_program
trap 'kill $other $server 2>/dev/null; rm -rf "$dir"' EXIT
export HOME=$dir/home
checkout=$HOME/.local/share/orchestra/repos/o/r; config=$checkout-tasks/t.config/.orchestra
mkdir -p "$checkout" "$config" "$HOME/.config/orchestra"
echo $secret > "$HOME/.config/orchestra/secrets.json"
echo $secret > "$checkout-tasks/other"
python3 -c '
import socket, sys, time
s = socket.socket(); s.bind(("127.0.0.1", 0)); s.listen()
print(s.getsockname()[1], flush=True); time.sleep(300)' > "$dir/port" & server=$!
while [ ! -s "$dir/port" ] && kill -0 $server 2>/dev/null; do sleep 0.1; done
port=$(cat "$dir/port")
[ -n "$port" ] || { echo "cannot listen on 127.0.0.1, which the check of the network needs" >&2; no_port=1; }

# The call orchestra makes, `hostRunScript` in Orchestra/Exec/Backend.lean: `env` with nothing of the
# daemon's environment but a few variables, and `bash` looked up on the PATH among them.
orchestra() { # orchestra [ARGS]: the repository's validation.sh, in place of this process
  # group=setsid gives it a process group of its own, as for a run that can be cancelled.
  exec ${group:-} env -i PATH="$path" HOME="$HOME" TMPDIR="$dir" ${force:+"$force"} bash "$config/validation.sh" "$@"
}
run() { # run BODY [ARGS]: BODY as the repository's validation.sh
  printf '%s\n' "$1" > "$config/validation.sh"; shift
  (cd "$checkout" && orchestra "$@" 2>&1)
}
use() { wrapper=$1; path=${1%/*}:$PATH; } # the wrapper that orchestra's call is to reach
ok() { if [ "$2" = "$3" ]; then echo "ok      $1"; else echo "FAILED  $1: $2"; failed=1; fi; }

variant() { # variant NAME SETTING=VALUE...: a copy of the wrapper with other settings
  local copy=$dir/$1/bash line; shift
  mkdir -p "${copy%/*}"; cp "$wrapper" "$copy"
  for line; do
    sed -i "s|^${line%%=*}=.*|$line|" "$copy"
    grep -qxF -- "$line" "$copy" || { echo "the wrapper has no setting ${line%%=*}" >&2; exit 2; }
  done
  echo "$copy"
}
refuses() { # refuses WHAT WRAPPER REASON: it exits with 126 and names the REASON
  local out code
  out=$(use "$2"; run 'echo ran'); code=$?
  case "$code $out" in "126 closed-scripts: "*"$3"*) out=refused ;; esac
  ok "it refuses $1" "$out" refused
}

# The PATH. An `env` that is given one looks `bash` up on it.
use "$wrapper"
if [ -n "$daemon_path" ]; then
  found=$(PATH=$daemon_path; type -P bash)
  [ "$found" -ef "$wrapper" ] && found=$wrapper
  ok "the daemon's bash is the wrapper" "$found" "$wrapper"
  [ "$found" = "$wrapper" ] && path=$daemon_path
else
  echo "NOT RUN the daemon's bash is the wrapper: no PATH given"
fi
[ "${wrapper##*/}" = bash ] || { echo "$wrapper must be called bash for orchestra to reach it" >&2; exit 2; }

# Programs the daemon's user could replace.
mkdir "$dir/programs"; cp "$(type -P true)" "$dir/programs/mine"; ln -s /usr/bin/env "$dir/programs/link"
for setting in real_bash bwrap; do
  refuses "a $setting looked up on the PATH" "$(variant "$setting-name" $setting=mine)" "not a full path"
  refuses "a $setting this user can write" "$(variant "$setting-mine" "$setting=$dir/programs/mine")" "can write"
  refuses "a $setting that is a symbolic link" "$(variant "$setting-link" "$setting=$dir/programs/link")" "symbolic link"
  chmod 555 "$dir/programs/mine"
  refuses "a $setting this user owns" "$(variant "$setting-own" "$setting=$dir/programs/mine")" "can write"
  chmod 755 "$dir/programs/mine"
done

ok "the wrapper passes other calls on" "$("$wrapper" -c 'cat "$HOME/.config/orchestra/secrets.json"')" $secret
attempts() { # what a script can and cannot do; not run if none runs, since many would then pass
  local out script
  rm -rf "$checkout"; mkdir "$checkout"
  out=$(run 'echo ran'); ok "a script runs" "$out" ran
  [ "$out" = ran ] || { echo "NOT RUN the other checks of this group"; return; }
  ok "a script gets its arguments" "$(run 'echo "$1|$2"' 'a b' c)" "a b|c"
  run 'exit 7' > /dev/null; ok "its exit code comes back" $? 7
  run 'echo built > result; echo t > /tmp/t' > /dev/null
  ok "it writes in the checkout" "$(cat "$checkout/result" 2>&1)" built
  ok "its /tmp is its own" "$(ls /tmp/t 2>/dev/null)" ""
  ok "it reads a ~/.elan that is a link" "$(run 'cat "$HOME/.elan/file" 2>&1')" toolchain
  ok "it cannot read orchestra's secrets" "$(run 'cat "$HOME/.config/orchestra/secrets.json" 2>/dev/null')" ""
  ok "it cannot read beside the checkout" "$(run 'cat ../r-tasks/other 2>/dev/null')" ""
  ok "it cannot change the scripts" "$(run 'echo x 2>/dev/null > "${0%/*}/new" && echo changed')" ""
  ok "it cannot read other programs' environment" "$(run 'cat /proc/[0-9]*/environ 2>/dev/null | tr "\0" "\n" | grep "^SECRET="')" ""
  ok "it cannot reach files through /proc" "$(run 'cat /proc/[0-9]*/root'"$HOME"'/.config/orchestra/secrets.json 2>/dev/null')" ""
  run "kill -9 $other" > /dev/null; sleep 0.2
  ok "it cannot stop other programs" "$(kill -0 $other 2>&1)" ""
  if [ -n "${no_port:-}" ]; then
    echo "NOT RUN it cannot reach this machine's services"; failed=1
  else
    ok "it cannot reach this machine's services" "$(run "(exec 3<>/dev/tcp/127.0.0.1/$port) 2>/dev/null && echo reached")" ""
  fi
  (cd "$HOME" && orchestra > /dev/null 2>&1)
  ok "it refuses a checkout that holds the home directory" $? 126
  echo 'sleep 4; touch survived' > "$config/validation.sh"
  (cd "$checkout" && group=setsid && orchestra) & script=$!
  sleep 1; kill -9 -- -$script; wait $script 2>/dev/null; sleep 4
  ok "it ends with the process that started it" "$(ls "$checkout/survived" 2>/dev/null)" ""
}

ln -s "$HOME" "$HOME/.elan"
refuses "a ~/.elan that leads to the home directory" "$wrapper" "contains the home directory"
rm "$HOME/.elan"; mkdir "$dir/elan"; echo toolchain > "$dir/elan/file"; ln -s "$dir/elan" "$HOME/.elan"

echo "-- as installed"
attempts

echo "-- where a fresh /proc is not allowed"
kill -0 $other 2>/dev/null || other_program
# The wrapper is told that it is not, with either value of the setting.
force=CLOSED_SCRIPTS_NO_FRESH_PROC=1; installed=$wrapper
use "$(variant no-host-proc host_proc=no)"
ok "a script does not run without host_proc=yes" "$(run 'echo ran')" \
  "closed-scripts: a fresh /proc cannot be mounted here, and host_proc=yes is not set"
wrapper=$installed; use "$(variant host-proc host_proc=yes)"
ok "with host_proc=yes it gets this machine's /proc" "$(run "[ -e /proc/$other/stat ] && echo seen")" seen
attempts
exit $failed
