export ALTERNATE_EDITOR=""
if [ -n "${INSIDE_EMACS}" ]; then
    # Never `emacsclient -t' inside Emacs (vterm, shell, claude-code-ide...):
    # the daemon would open a tty frame on the very pty it hosts, and its
    # writes to that pty can only be drained by itself, so Emacs deadlocks.
    # Plain emacsclient opens the file in an existing frame; finish with C-x #.
    # (.spacemacs also sets this, but a login shell would override it here.)
    export EDITOR="emacsclient"
else
    export EDITOR="emacsclient -t"       # $EDITOR opens in terminal
fi
#export VISUAL="emacsclient -c -a emacs"  # $VISUAL opens in GUI mode

if [ -n "${EMACS}" ]; then
    export _ZSH_AUTOSUGGEST_DISABLED=true
fi
