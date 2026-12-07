# Enable colors and change prompt
#autoload -U colors && colors
#PS1="%B%{$fg[red]%}[%{$fg[yellow]%}%n%{$fg[green]%}@%{$fg[blue]%}%M %{$fg[magenta]%}%~%{$fg[red]%}]%{$reset_color%}$%b "

autoload -U colors && colors
autoload -Uz vcs_info
setopt prompt_subst

zstyle ':vcs_info:*' enable git
zstyle ':vcs_info:*' check-for-changes true
zstyle ':vcs_info:*' use-prompt-escapes yes
zstyle ':vcs_info:git:*' formats ' %F{magenta}git:(%F{red}%b%F{magenta})%f'
zstyle ':vcs_info:git:*' actionformats ' %F{magenta}git:(%F{red}%b%F{yellow}|%a%F{magenta})%f'

prompt_git_dirty() {
    git rev-parse --is-inside-work-tree >/dev/null 2>&1 || return

    if ! git diff --no-ext-diff --quiet 2>/dev/null || ! git diff --no-ext-diff --cached --quiet 2>/dev/null; then
        print -r -- ' %F{yellow}✗%f'
    fi
}

precmd_update_prompt() {
    vcs_info
}

precmd_functions+=(precmd_update_prompt)

PROMPT='%B%F{green}➜ %F{cyan}%c${vcs_info_msg_0_}$(prompt_git_dirty) %f%b'

# Behavior
setopt autocd
setopt interactive_comments
setopt appendhistory
setopt sharehistory
setopt hist_ignore_dups
setopt hist_ignore_all_dups
setopt hist_save_no_dups
setopt hist_find_no_dups
setopt hist_reduce_blanks
setopt extendedhistory

# Disable Ctrl-S to freeze terminal
[[ -t 0 ]] && stty stop undef

HISTSIZE=200000
SAVEHIST=200000
HISTFILE="${XDG_CACHE_HOME:-$HOME/.cache}/zsh/history"

# Ensure history dir exists
mkdir -p "${HISTFILE:h}"

# Load aliases and shortcuts
[[ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/shortcutrc" ]] && source "${XDG_CONFIG_HOME:-$HOME/.config}/shell/shortcutrc"
[[ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/aliasrc" ]] && source "${XDG_CONFIG_HOME:-$HOME/.config}/shell/aliasrc"
[[ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/zshnameddirrc" ]] && source "${XDG_CONFIG_HOME:-$HOME/.config}/shell/zshnameddirrc"

# Completion
autoload -Uz compinit
zmodload zsh/complist

: ${XDG_CACHE_HOME:=$HOME/.cache}
mkdir -p "$XDG_CACHE_HOME/zsh"
# Only rebuild zcompdump if older than 24h; otherwise skip the security check
_zcompdump="$XDG_CACHE_HOME/zsh/zcompdump"
if [[ -n "$_zcompdump"(#qN.mh+24) ]]; then
    compinit -d "$_zcompdump"
else
    compinit -C -d "$_zcompdump"
fi
unset _zcompdump

zstyle ':completion:*' menu select
zstyle ':completion:*' special-dirs false
zstyle ':completion:*' matcher-list \
    'm:{a-zA-Z}={A-Za-z}' \
    'r:|[._-]=* r:|=*' \
    'l:|=* r:|=*'
zstyle ':completion:*' list-colors "${(s.:.)LS_COLORS}"
zstyle ':completion:*' group-name ''
zstyle ':completion:*:descriptions' format '%F{yellow}%d%f'
zstyle ':completion:*' list-separator ' — '
zstyle ':completion:*' file-sort name
zstyle ':completion:*' squeeze-slashes true

# Vim mode
bindkey -v
export KEYTIMEOUT=1

# Vim keys in completion menu
bindkey -M menuselect 'h' vi-backward-char
bindkey -M menuselect 'k' vi-up-line-or-history
bindkey -M menuselect 'l' vi-forward-char
bindkey -M menuselect 'j' vi-down-line-or-history

# Backspace / delete
bindkey -v '^?' backward-delete-char
# ^[[P is the original
# bindkey '^[[3~' delete-char
bindkey '^[[P' delete-char
bindkey -M vicmd '^[[3~' vi-delete-char
bindkey -M visual '^[[3~' vi-delete

# Edit command line in vim
autoload edit-command-line
zle -N edit-command-line
bindkey '^e' edit-command-line
bindkey -M vicmd '^e' edit-command-line

# Cursor shape
function _set_cursor_block() {
    echo -ne '\e[1 q'
}

function _set_cursor_beam() {
    echo -ne '\e[5 q'
}

function zle-keymap-select () {
    case $KEYMAP in
        vicmd) _set_cursor_block ;;
        viins|main) _set_cursor_block ;;
    esac
}
zle -N zle-keymap-select

zle-line-init() {
    zle -K viins
    _set_cursor_block
}
zle -N zle-line-init

precmd_functions+=(_set_cursor_block)
_set_cursor_block

# Keybinds
bindkey -s '^f' 'pmux\n'

# PATH
export PATH="$HOME/.local/bin:/usr/local/go/bin:$PATH"

# NVM (lazy-loaded — sourcing nvm.sh costs 300-600ms, so defer until first use)
# NVM_DIR is set in .zshenv via $XDG_DATA_HOME; re-asserting here for clarity.
: "${NVM_DIR:=${XDG_DATA_HOME:-$HOME/.local/share}/nvm}"
export NVM_DIR

_nvm_load() {
    unset -f nvm node npm npx opencode _nvm_load
    if [[ -s "/usr/share/nvm/init-nvm.sh" ]]; then
        source /usr/share/nvm/init-nvm.sh
    elif [[ -s "$NVM_DIR/nvm.sh" ]]; then
        source "$NVM_DIR/nvm.sh"
        [[ -s "$NVM_DIR/bash_completion" ]] && source "$NVM_DIR/bash_completion"
    fi
}
nvm()  { _nvm_load; nvm  "$@"; }
node() { _nvm_load; node "$@"; }
npm()  { _nvm_load; npm  "$@"; }
npx()  { _nvm_load; npx  "$@"; }
opencode() { _nvm_load; opencode "$@"; }  # nvm-global binary; needs nvm bin on PATH

# Auto-use local node version when entering a project (lazy — only if .nvmrc present)
autoload -U add-zsh-hook
load-nvmrc() {
    [[ -f .nvmrc ]] || return
    _nvm_load
    local node_version="$(<.nvmrc)"
    local current_version="$(nvm version "$node_version")"
    if [[ "$current_version" = "N/A" ]]; then
        nvm install "$node_version"
    elif [[ "$(nvm current)" != "$current_version" ]]; then
        nvm use "$node_version" >/dev/null
    fi
}
add-zsh-hook chpwd load-nvmrc

# fzf — gruvbox colors (inlined from kara's generated fzf-theme.sh).
# bg:-1 / bg+:-1 keep fzf transparent on top of foot's #282828.
# Strip any inherited --color= tokens first to avoid accumulation
# when nested shells source this file.
_fzf_strip_colors() {
    local s="$1" out="" w
    for w in ${(z)s}; do
        [[ "$w" == --color=* ]] && continue
        out="${out:+$out }$w"
    done
    print -r -- "$out"
}
export FZF_DEFAULT_OPTS="$(_fzf_strip_colors "${FZF_DEFAULT_OPTS:-}") --color=bg:-1,bg+:-1,fg:#ebdbb2,fg+:#fbf1c7,hl:#d79921,hl+:#fabd2f,info:#a89984,prompt:#d79921,pointer:#fabd2f,marker:#b8bb26,spinner:#d3869b,header:#83a598"
unfunction _fzf_strip_colors

# Session env — was sourced from kara's generated session-theme.sh.
export GTK_THEME=Adwaita-dark
export XCURSOR_THEME=Banana
export XCURSOR_SIZE=34

# Plugins (load order matters: fast-syntax-highlighting BEFORE zsh-autosuggestions)
[[ -f /usr/share/zsh/plugins/fast-syntax-highlighting/fast-syntax-highlighting.plugin.zsh ]] && \
    source /usr/share/zsh/plugins/fast-syntax-highlighting/fast-syntax-highlighting.plugin.zsh
[[ -f /usr/share/zsh/plugins/zsh-autosuggestions/zsh-autosuggestions.zsh ]] && \
    source /usr/share/zsh/plugins/zsh-autosuggestions/zsh-autosuggestions.zsh

pfetch
#fastfetch

# bun completions
[ -s "$HOME/.bun/_bun" ] && source "$HOME/.bun/_bun"

# bun
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"

alias claudeA='CLAUDE_CONFIG_DIR=~/.claudeA claude'
alias claudeB='CLAUDE_CONFIG_DIR=~/.claudeB claude'

alias tclaude='export ANTHROPIC_BASE_URL=http://localhost:3456 && nvm use node && teamclaude run'

# Skate 3 Skater Switcher
alias skater="~/skate3-saves/skater-switch.sh"

export WINEPREFIX=~/.local/share/games/prefixes/default

# Private secrets (API keys etc.) live in ~/.zshrc.local, outside this repo
[ -f "$HOME/.zshrc.local" ] && source "$HOME/.zshrc.local"
