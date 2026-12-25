# Drives lask's completion script as zsh does on TAB (tasks/smoke.lask):
# completion.zsh <script> <word>...  completes the last word. The words
# leave out `lask` itself.
emulate -L zsh
compdef() { : }
_describe() { shift 3; local arr=$1; print -r -- "${(P)arr}" }
_message() { print -r -- "$2" }
_files() { print -r -- "FILES" }
source $1; shift
typeset -ga words; words=(lask "$@")
typeset -gi CURRENT=$#words
_lask
