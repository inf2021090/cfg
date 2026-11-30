# --- 1. ΙΣΤΟΡΙΚΟ (History) ---
HISTFILE=~/.zsh_history
HISTSIZE=10000
SAVEHIST=10000
setopt histignorealldups sharehistory appendhistory inc_append_history

if [ -f "$HOME/.local/share/icons-in-terminal/icons_bash.sh" ]; then
    source "$HOME/.local/share/icons-in-terminal/icons_bash.sh"
fi
# --- 2. KEYBINDINGS (Για να δουλεύουν σωστά Home, End, Delete, Ctrl+Βελάκια) ---
bindkey -e
bindkey '^[[H' beginning-of-line        # Home
bindkey '^[[F' end-of-line              # End
bindkey '^[[3~' delete-char             # Delete
bindkey '^[[1;5C' forward-word          # Ctrl + Δεξί βελάκι
bindkey '^[[1;5D' backward-word         # Ctrl + Αριστερό βελάκι
bindkey '^H' backward-kill-word         # Ctrl + Backspace

# --- 3. AUTOCOMPLETION (Το έξυπνο Tab completion από το default σου) ---
autoload -Uz compinit
compinit

zstyle ':completion:*' auto-description 'specify: %d'
zstyle ':completion:*' completer _expand _complete _correct _approximate
zstyle ':completion:*' format 'Completing %d'
zstyle ':completion:*' group-name ''
zstyle ':completion:*' menu select=2
eval "$(dircolors -b)"
zstyle ':completion:*:default' list-colors ${(s.:.)LS_COLORS}
zstyle ':completion:*' list-colors ''
zstyle ':completion:*' list-prompt %SAt %p: Hit TAB for more, or the character to insert%s
zstyle ':completion:*' matcher-list '' 'm:{a-z}={A-Z}' 'm:{a-zA-Z}={A-Za-z}' 'r:|[._-]=* r:|=* l:|=*'
zstyle ':completion:*' menu select=long
zstyle ':completion:*' select-prompt %SScrolling active: current selection at %p%s
zstyle ':completion:*' use-compctl false
zstyle ':completion:*' verbose true

zstyle ':completion:*:*:kill:*:processes' list-colors '=(#b) #([0-9]#)*=0=01;31'
zstyle ':completion:*:kill:*' command 'ps -u $USER -o pid,%cpu,tty,cputime,cmd'

# --- 4. ΧΡΗΣΙΜΑ ALIASES ---
#alias ls='ls --color=auto'
#alias ll='ls -lah --color=auto'
alias ls='lsd'
alias lf='yazi'
alias grep='grep --color=auto'

# Yazi wrapper: όταν κλείνεις το yazi με 'q', σε αφήνει στον φάκελο που ήσουν
function y() {
	local tmp="$(mktemp -t "yazi-cwd.XXXXXX")" cwd
	yazi "$@" --cwd-file="$tmp"
	if cwd="$(command cat -- "$tmp")" && [ -n "$cwd" ] && [ "$cwd" != "$PWD" ]; then
		builtin cd -- "$cwd"
	fi
	rm -f -- "$tmp"
}

# --- 5. AUTOSUGGESTIONS ---
if [ -f /usr/share/zsh-autosuggestions/zsh-autosuggestions.zsh ]; then
    source /usr/share/zsh-autosuggestions/zsh-autosuggestions.zsh
    ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE='fg=#686182'
fi

# --- 6. CUSTOM PROMPT (Εδώ θα βάλουμε αυτό που θα μου δείξεις!) ---
# Προσωρινό καθαρό prompt μέχρι να στήσουμε το δικό σου:
PROMPT='%F{#f2b749}%~%f %F{#e85d56}❯%f '

# --- 7. SYNTAX HIGHLIGHTING (Πάντα στο τέλος του αρχείου!) ---
if [ -f /usr/share/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh ]; then
    source /usr/share/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh
fi

# --- 6. CUSTOM PROMPT (Fox Theme - 100% Pure Zsh χωρίς Oh My Zsh) ---
autoload -Uz colors && colors
autoload -Uz vcs_info
setopt PROMPT_SUBST

# Ρύθμιση Git info (αντί για το git_prompt_info του Oh My Zsh)
zstyle ':vcs_info:*' enable git
zstyle ':vcs_info:*' check-for-changes true
zstyle ':vcs_info:*' unstagedstr " %{$fg[red]%}✗%{$reset_color%}"
zstyle ':vcs_info:*' stagedstr " %{$fg[red]%}✗%{$reset_color%}"
zstyle ':vcs_info:git:*' formats "-%{$fg[cyan]%}[%{$reset_color%}%{$fg_bold[white]%}: %{$fg_bold[yellow]%}%b%u%c%{$reset_color%}%{$fg[cyan]%}]-"
zstyle ':vcs_info:git:*' actionformats "-%{$fg[cyan]%}[%{$reset_color%}%{$fg_bold[white]%}: %{$fg_bold[yellow]%}%b|%a%u%c%{$reset_color%}%{$fg[cyan]%}]-"

# Συνάρτηση που τρέχει πριν από κάθε prompt για να ελέγχει αν το repo είναι clean (✔) ή dirty (✗)
precmd() {
    vcs_info
    if [[ -n ${vcs_info_msg_0_} ]]; then
        if [[ -z $(git status --porcelain 2>/dev/null) ]]; then
            GIT_STATUS_STR="-%{$fg[cyan]%}[%{$reset_color%}%{$fg_bold[white]%}: %{$fg_bold[yellow]%}$(git branch --show-current 2>/dev/null) %{$fg[green]%}✔%{$reset_color%}%{$fg[cyan]%}]-"
        else
            GIT_STATUS_STR="-%{$fg[cyan]%}[%{$reset_color%}%{$fg_bold[white]%}: %{$fg_bold[yellow]%}$(git branch --show-current 2>/dev/null) %{$fg[red]%}✗%{$reset_color%}%{$fg[cyan]%}]-"
        fi
    else
        GIT_STATUS_STR=""
    fi
}

PROMPT='%{$fg[cyan]%}┌[%{$fg_bold[white]%}%n%{$reset_color%}%{$fg[cyan]%}☮%{$fg_bold[white]%}%M%{$reset_color%}%{$fg[cyan]%}]%{$fg[white]%}-%{$fg[cyan]%}(%{$fg_bold[blue]%}%~%{$reset_color%}%{$fg[cyan]%})${GIT_STATUS_STR}
└> % %{$reset_color%}'
export _JAVA_OPTIONS="-Dsun.java2d.uiScale=1"
export XDG_DATA_DIRS="/var/lib/snapd/desktop:${XDG_DATA_DIRS:-/usr/local/share:/usr/share}"
alias config='/usr/bin/git --git-dir=$HOME/.cfg/ --work-tree=$HOME'
