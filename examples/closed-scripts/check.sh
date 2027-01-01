#!/usr/bin/env bash
# check.sh WRAPPER: tries the installed wrapper on this machine, as the daemon's user. It makes a
# home directory with a made-up secret and a checkout in a temporary folder, and lets a script try
# what it must not be able to do. Needs python3, for the network.
set -u
wrapper=$(realpath "${1:?usage: check.sh WRAPPER}")
dir=$(mktemp -d); failed=0
secret=made-up-secret
SECRET=$secret sleep 300 & other=$!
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
until [ -s "$dir/port" ]; do sleep 0.1; done
port=$(cat "$dir/port")

run() { # run BODY [ARGS]: BODY as the repository's validation.sh
  printf '%s\n' "$1" > "$config/validation.sh"; shift
  (cd "$checkout" && "$wrapper" "$config/validation.sh" "$@" 2>&1)
}
ok() { if [ "$2" = "$3" ]; then echo "ok      $1"; else echo "FAILED  $1: $2"; failed=1; fi; }

ok "the wrapper passes other calls on" "$("$wrapper" -c 'cat "$HOME/.config/orchestra/secrets.json"')" $secret
ok "a script gets its arguments" "$(run 'echo "$1|$2"' 'a b' c)" "a b|c"
run 'exit 7' > /dev/null; ok "its exit code comes back" $? 7
run 'echo built > result; echo t > /tmp/t' > /dev/null
ok "it writes in the checkout" "$(cat "$checkout/result" 2>&1)" built
ok "its /tmp is its own" "$(ls /tmp/t 2>/dev/null)" ""
ok "it cannot read orchestra's secrets" "$(run 'cat "$HOME/.config/orchestra/secrets.json" 2>/dev/null')" ""
ok "it cannot read beside the checkout" "$(run 'cat ../r-tasks/other 2>/dev/null')" ""
ok "it cannot change the scripts" "$(run 'echo x 2>/dev/null > "${0%/*}/new" && echo changed')" ""
ok "it cannot read other programs' environment" "$(run 'cat /proc/[0-9]*/environ 2>/dev/null | tr "\0" "\n" | grep "^SECRET="')" ""
ok "it cannot reach files through /proc" "$(run 'cat /proc/[0-9]*/root'"$HOME"'/.config/orchestra/secrets.json 2>/dev/null')" ""
run "kill -9 $other" > /dev/null; sleep 0.2
ok "it cannot stop other programs" "$(kill -0 $other 2>&1)" ""
ok "it cannot reach this machine's services" "$(run "(exec 3<>/dev/tcp/127.0.0.1/$port) 2>/dev/null && echo reached")" ""
(cd "$HOME" && "$wrapper" "$config/validation.sh" > /dev/null 2>&1)
ok "it refuses a checkout that holds the home directory" $? 126
echo 'sleep 4; touch survived' > "$config/validation.sh"
(cd "$checkout" && exec setsid "$wrapper" "$config/validation.sh") & script=$!
sleep 1; kill -9 -- -$script; wait $script 2>/dev/null; sleep 4
ok "it ends with the process that started it" "$(ls "$checkout/survived" 2>/dev/null)" ""
exit $failed
