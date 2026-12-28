# start emacs daemon
alias edae="emacs --daemon"
# open up running emacs daemon
alias ec="emacsclient -c -a '' -n"
# set emacs client as editor
# export EDITOR=ec

#cd into git parent directory
cg() {
    cd "$(git rev-parse --show-toplevel)"
    if [ -n "$1" ]
        then
	    cd $1
    fi
}

#cd into git parent directory if in submodule
cgg() {
    cd "$(git rev-parse --show-superproject-working-tree)"
}

bak () {
    mv "$1"  "$1.bak"
}
unbak () {
    mv "$1.bak"  "$1"
}

cdls() { 
    cd "$@" && ls; 
}

alias k=kubectl
alias kc='kubectl config use-context'
alias kcc='kubectl config current-context'
alias wk='watch kubectl'
alias ws='ssh -tt workspace-benbellick "tmux new -A -s main"'

alias pupp='pup --org prod'
alias pups='DD_SITE=ddstaging.datadoghq.com pup --org staging'
alias p='pi'

#use direnv
# eval "$(direnv hook zsh)"

# AI tool config directories
export OPENCODE_CONFIG_DIR="$HOME/config/ai/opencode"
export CLAUDE_CONFIG_DIR="$HOME/config/ai/claude"
export PI_CODING_AGENT_DIR="$HOME/config/ai/pi"
if [[ -f "$PI_CODING_AGENT_DIR/.setup-profile" ]]; then
    pi_profile="$(<"$PI_CODING_AGENT_DIR/.setup-profile")"
    if [[ -n "$pi_profile" && "$pi_profile" != "none" ]]; then
        export PI_CODING_AGENT_DIR="$PI_CODING_AGENT_DIR/.generated/$pi_profile"
    fi
    unset pi_profile
fi
