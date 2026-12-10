function realias() {
    source ~/dotfiles/.zsh-alias.sh
}

function venv() {
    python3.13 -m venv venv && . venv/bin/activate
}

function ffl() {
    find . -name \*${1}\*
}

function activate() {
    . {.venv,venv}/bin/activate
}

function jump() {
    if [[ -z "${1}" ]]; then
        cd $JUMP_CODE_HOME
        return
    fi

    START=$(pwd)
    cd $JUMP_CODE_HOME
    setopt nonomatch
    TARGET=$(fd --type d --full-path --max-depth 4 --exclude docs -F ${1%/} $JUMP_CODE_HOME | head -n 1)
    if [[ -z "${TARGET}" ]]; then
        echo Not found
        cd "${START}"
        return
    fi
    cd ${TARGET}
    setopt nomatch
}

function grbpr() {
    # "git rebase for a pull request"
    git fetch --all
    git rebase -i $(git merge-base origin/master HEAD)
}


function new-mr() {
    glab mr create --fill  --web
}


function smolvm-ls() {
    smolvm machine ls --json |  yq -r '.[]? | .name'
}

# Run a command forcing it to output color, then `less` interpreting the colors.
# CLICOLOR_FORCE rather than `unbuffer`: under a pty, bd (and other termenv
# tools) query the terminal and wait ~4s for a reply that never comes.
function less-r () {
    CLICOLOR_FORCE=1 "$@" | less -R
}

# Open and in-progress beads in an epic. Usage: bd-epic <epic-id> [extra bd list flags]
function bd-epic() {
    local epic="$1"
    shift
    bd list --parent "$epic" --status open,in_progress -n 0 "$@"
}

# gmi (lieer) works on the current directory; this wrapper points it at the
# mail directory from anywhere. -C is an option of the subcommand, so it goes
# after the action: `gmi pull`, `gmi push`, `gmi sync`.
function gmi() {
    if [[ $# -eq 0 ]]; then
        /Users/gmarceau/.local/bin/gmi
        return
    fi
    local action="$1"
    shift
    /Users/gmarceau/.local/bin/gmi "$action" -C /opt/mail/gmarceau.gmail "$@"
}

function cpu_temp {
    sudo powermetrics --samplers smc |grep -i "CPU die temperature"
}

function sparkling {
    mosh sparkling
}
