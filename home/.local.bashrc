# ~/.local.bashrc: sourced from .bashrc in order to separate default
# .bashrc file from personal customizations.

################################################################################
# Binaries.
################################################################################

# The dotfiles repo's bin/ (status, ...), linked by provision.
export PATH=$PATH:~/.bin

# Tab after `gui`: its tools (and help, list), as `gui list` has them, so a new
# tool is completed without a change here. After a tool's name: its options,
# from its --help, and for refresh_stats its modes too; otherwise files.
_gui_complete() {
    local cur=${COMP_WORDS[COMP_CWORD]} words=
    if [ "$COMP_CWORD" -eq 1 ]; then
        words="help list $(gui list 2>/dev/null | awk 'NR > 2 { print $1 }')"
    elif [[ $cur == -* ]]; then
        words=$(gui "${COMP_WORDS[1]}" --help 2>/dev/null | grep -oE -- '--[a-z][a-z0-9-]*' | sort -u)
    elif [ "${COMP_WORDS[1]}" = refresh_stats ] && [ "$COMP_CWORD" -eq 2 ]; then
        words="always efficient off"
    fi
    COMPREPLY=($(compgen -W "$words" -- "$cur"))
}
complete -o bashdefault -o default -F _gui_complete gui

################################################################################
# Prompt.
################################################################################

if [[ "$TERM" != "dumb" ]]; then
    eval "$(oh-my-posh init bash --config ~/.blue-owl-custom.omp.json)"
fi

##### Fuzzy search.

export FZF_DEFAULT_OPTS="--multi --height=50% --preview 'echo {} |
sed \"s/ @@ /\\n/g\" | bat --color=always --style=numbers -l sh -'
--preview-window=bottom,5,wrap"

################################################################################
# Flyline.
################################################################################

# Enables the flyline builtin and configures it. Kept in its own file because
# flyline has no config file of its own -- every setting is a command that has
# to re-run in each shell.
if [ -f ~/.flyline.conf ]; then
    . ~/.flyline.conf
fi

################################################################################
# Conda.
################################################################################

# Replaces the block `conda init` writes, which starts Python twice and delays
# every prompt by ~1 s. conda.sh only defines the `conda` shell function. Base's
# binaries go on PATH instead of a full `conda activate base`, so there is no
# "(base)" marker and base's activate.d hooks don't run.
if [ -f ~/anaconda3/etc/profile.d/conda.sh ]; then
    . ~/anaconda3/etc/profile.d/conda.sh
    export PATH=~/anaconda3/bin:$PATH
fi
