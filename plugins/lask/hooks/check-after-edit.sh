#!/bin/sh
# PostToolUse (Write|Edit|MultiEdit|Bash): after a .lask file is written,
# run `lask check` on the project that holds it, and show the agent what it
# reports. A Bash command counts when it names a .lask file (sed -i, cat >,
# mv, ...) and is not lask itself; its project is found from the session's
# working directory.
#
# Valid with no advisory: nothing. Errors or advisories: exit 2, which
# Claude Code shows the agent with stderr (the edit has already happened).
input=$(cat)

# A field of the hook's JSON input: with jq when there is one, else a plain
# match that is enough for a path.
field() {
  if command -v jq >/dev/null 2>&1; then
    printf '%s' "$input" | jq -r "$1 // empty"
  else
    printf '%s' "$input" | sed -n "s/.*\"$2\"[[:space:]]*:[[:space:]]*\"\([^\"]*\)\".*/\1/p" | head -n 1
  fi
}

tool=$(field '.tool_name' tool_name)
if [ "$tool" = "Bash" ]; then
  cmd=$(field '.tool_input.command' command)
  case "$cmd" in *.lask*) ;; *) exit 0 ;; esac
  case "$cmd" in lask\ *) exit 0 ;; esac
  cwd=$(field '.cwd' cwd)
  [ -n "$cwd" ] || cwd=$(pwd)
  file="$cwd/main.lask"
else
  file=$(field '.tool_input.file_path' file_path)
  case "$file" in *.lask) ;; *) exit 0 ;; esac
fi
command -v lask >/dev/null 2>&1 || exit 0

# The project: the nearest directory at or above the file with a main.lask.
dir=$(dirname "$file")
while [ ! -f "$dir/main.lask" ] && [ "$dir" != "/" ] && [ "$dir" != "." ]; do dir=$(dirname "$dir"); done
[ -f "$dir/main.lask" ] || exit 0

out=$(cd "$dir" && lask check --no-color 2>&1)
status=$?
[ "$status" -eq 0 ] && [ "$out" = "the module is valid" ] && exit 0

{
  if [ "$status" -eq 0 ]; then
    echo "lask check passed for $dir/main.lask, with advisories:"
  else
    echo "lask check failed for $dir/main.lask after this change. Nothing in the project runs until it passes:"
  fi
  printf '%s\n' "$out" | head -n 60
  echo
  echo "E-TYPE-WITHIN-EXCEEDED and E-TYPE-WITHIN-UNPROVEN mean a task reaches past a bound the project declares."
  echo "Do not widen a 'within' or an 'access' declaration, or add #local, a volume, an egress entry, a network"
  echo "or a secret to make them pass: tell the user what the task needs and let them decide."
} >&2
exit 2
