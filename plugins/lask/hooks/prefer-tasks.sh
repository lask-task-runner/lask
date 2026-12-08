#!/bin/sh
# PreToolUse (Bash): when the agent is about to run, on this machine, a
# program that the project's main.lask runs in a container, remind it once a
# session that Lask runs it there, inside the project's bounds. It never
# blocks the command.
input=$(cat)

field() {
  if command -v jq >/dev/null 2>&1; then
    printf '%s' "$input" | jq -r "$1 // empty"
  else
    printf '%s' "$input" | sed -n "s/.*\"$2\"[[:space:]]*:[[:space:]]*\"\([^\"]*\)\".*/\1/p" | head -n 1
  fi
}

cmd=$(field '.tool_input.command' command)
cwd=$(field '.cwd' cwd)
session=$(field '.session_id' session_id)
command -v lask >/dev/null 2>&1 || exit 0

# The program the command starts: its first word after any VAR=value.
word=$(printf '%s\n' "$cmd" | head -n 1 | awk '{ for (i = 1; i <= NF; i++) if ($i !~ /^[A-Za-z_][A-Za-z0-9_]*=/) { print $i; exit } }')
case "$word" in
  ""|lask|*/*|*[!A-Za-z0-9._+-]*) exit 0 ;;
  # the shell's own, and tools too common to be worth a reminder
  cd|echo|printf|test|true|false|exit|export|set|sh|bash|cat|ls|mkdir|rm|cp|mv|touch|grep|sed|awk|head|tail|find|git|gh) exit 0 ;;
esac

dir=${cwd:-.}
while [ ! -f "$dir/main.lask" ] && [ "$dir" != "/" ] && [ "$dir" != "." ]; do dir=$(dirname "$dir"); done
[ -f "$dir/main.lask" ] || exit 0

# Is it run in a container there? (lask envs commands: ENVIRONMENT PROGRAM USED BY)
(cd "$dir" && lask envs commands --no-color 2>/dev/null) |
  awk -v w="$word" 'NR > 1 && $2 == w && $1 != "#local" { found = 1 } END { exit !found }' || exit 0

# Once a session for each project.
mark="${TMPDIR:-/tmp}/lask-hook-$(printf '%s %s' "$session" "$dir" | cksum | cut -d ' ' -f 1)"
[ -e "$mark" ] && exit 0
: > "$mark"

printf '{"hookSpecificOutput":{"hookEventName":"PreToolUse","additionalContext":"%s"}}\n' \
  "This project's main.lask runs %WORD% in a pinned container, within the bounds the project declares. Run on this machine, it has neither. Prefer a task (lask run --help lists them) or lask cmd %WORD% ... for a single command, and run lask check after editing main.lask." |
  sed "s/%WORD%/$word/g"
