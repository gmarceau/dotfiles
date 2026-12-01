# PATH additions. Sourced from .zprofile (so non-interactive login shells,
# such as the one exec-path-from-shell starts, get them) and from .zshrc
# (shells that do not read .zprofile); `typeset -U` keeps the second pass
# from adding duplicates.
typeset -U path PATH

export PATH=$HOME/user-python-venv/bin:$PATH
export PATH="$HOME/.docker/bin:$PATH"
export PATH="$HOME/.cargo/bin:$PATH"
export PATH="/opt/homebrew/opt/ruby/bin:$PATH"
export PATH="/opt/homebrew/lib/ruby/gems/3.3.0/bin:$PATH"
export PATH="$HOME/.local/bin:$PATH"

for p in ~/dotfiles/*/path.zsh(N); do source $p; done
