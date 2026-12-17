# jump: cd to a directory under $JUMP_CODE_HOME by name fragment. Sourced
# from .zsh-alias.sh (so `realias' reloads it). jump_fd_search is also used
# by the completion in zsh-completions/_jump.

# Print the directories of $JUMP_CODE_HOME matching PREFIX, paths relative
# to $JUMP_CODE_HOME. If fd is missing, print an install hint and return 1.
jump_fd_search () {
    if ! command -v fd >/dev/null; then
        echo "jump: fd is not installed; it is needed to search $JUMP_CODE_HOME. Install it with: brew install fd" >&2
        return 1
    fi
    (cd $JUMP_CODE_HOME && fd --type d --full-path --max-depth 4 --exclude docs -F "$1")
}

function jump() {
    local START MATCHES TARGET
    if [[ -z "${1}" ]]; then
        cd $JUMP_CODE_HOME
        return
    fi

    START=$(pwd)
    MATCHES=$(jump_fd_search "${1%/}") || { cd "${START}"; return 1 }
    TARGET="${MATCHES%%$'\n'*}"
    if [[ -z "${TARGET}" ]]; then
        echo Not found
        cd "${START}"
        return
    fi
    cd "${JUMP_CODE_HOME}/${TARGET}"
}
