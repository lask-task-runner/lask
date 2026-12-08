#!/bin/sh
# PreToolUse (Write|Edit|MultiEdit): before an edit to a .lask file that
# adds or removes a line about what tasks may reach, ask the user.
#
# A line counts when it names `within` or `access`, or a run option or
# environment that reaches further: #local, volumes, egress, network,
# publish, base_access or base_mount. Removing one counts as well, since
# deleting a `within` widens every task it held. Such an edit is not
# refused: Claude Code asks the user, with the lines, whether to make it.
#
# Needs jq to read the edit; without it, the hook does nothing.
command -v jq >/dev/null 2>&1 || exit 0
input=$(cat)

file=$(printf '%s' "$input" | jq -r '.tool_input.file_path // empty')
case "$file" in *.lask) ;; *) exit 0 ;; esac

tool=$(printf '%s' "$input" | jq -r '.tool_name // empty')
tmp=${TMPDIR:-/tmp}/lask-ask.$$
trap 'rm -f "$tmp.old" "$tmp.new"' EXIT
case "$tool" in
  Write)
    if [ -f "$file" ]; then cat "$file" >"$tmp.old"; else : >"$tmp.old"; fi
    printf '%s' "$input" | jq -r '.tool_input.content // ""' >"$tmp.new"
    ;;
  Edit)
    printf '%s' "$input" | jq -r '.tool_input.old_string // ""' >"$tmp.old"
    printf '%s' "$input" | jq -r '.tool_input.new_string // ""' >"$tmp.new"
    ;;
  MultiEdit)
    printf '%s' "$input" | jq -r '[.tool_input.edits[]?.old_string] | join("\n")' >"$tmp.old"
    printf '%s' "$input" | jq -r '[.tool_input.edits[]?.new_string] | join("\n")' >"$tmp.new"
    ;;
  *) exit 0 ;;
esac

pattern='(^|[^[:alnum:]_])(within|access)([^[:alnum:]_]|$)|#local|volumes|egress|network|publish|base_access|base_mount'

# The lines that match, trimmed, that one side has and the other does not.
lines() { grep -E "$pattern" "$1" | sed 's/^[[:space:]]*//; s/[[:space:]]*$//' | sort -u; }
lines "$tmp.old" >"$tmp.old.m"
lines "$tmp.new" >"$tmp.new.m"
added=$(comm -13 "$tmp.old.m" "$tmp.new.m")
removed=$(comm -23 "$tmp.old.m" "$tmp.new.m")
rm -f "$tmp.old.m" "$tmp.new.m"
[ -z "$added$removed" ] && exit 0

reason="This edit to $(basename "$file") changes what tasks may reach."
[ -n "$added" ] && reason="$reason
Adds:
$(printf '%s\n' "$added" | head -n 8 | sed 's/^/  + /')"
[ -n "$removed" ] && reason="$reason
Removes:
$(printf '%s\n' "$removed" | head -n 8 | sed 's/^/  - /')"
reason="$reason
lask check verifies tasks against these lines, so changing them is for you to decide."

jq -n --arg r "$reason" '{hookSpecificOutput: {hookEventName: "PreToolUse", permissionDecision: "ask", permissionDecisionReason: $r}}'
