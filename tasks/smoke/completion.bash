# Drives lask's completion script as bash does on TAB (tasks/smoke.lask):
# completion.bash <script> <word>...  completes the last word.
source "$1"; shift
COMP_WORDS=("$@")
COMP_CWORD=$(( $# - 1 ))
_lask
printf '%s\n' "${COMPREPLY[@]}"
