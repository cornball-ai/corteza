# Bash Readline edits the bottom row. Only submitted text goes to stdout.
# The controller consumes one line per submission, including multiline pastes.
submit_message() {
    local line=${READLINE_LINE//'%'/'%25'}
    printf '%s\n' "${line//$'\n'/'%0A'}"
    READLINE_LINE=
    READLINE_POINT=0
}

bind 'set horizontal-scroll-mode on'
bind 'set enable-bracketed-paste on'
bind 'set disable-completion on'
# This is a message composer. Keep Bash's shell expansion and external
# editor shortcuts out of its Readline keymap.
for action in shell-expand-line edit-and-execute-command glob-expand-word; do
    bind -u "$action" 2>/dev/null
done
bind -x '"\C-m":submit_message'
bind -x '"\C-j":submit_message'
IFS= read -e -r -p 'Message › ' _
