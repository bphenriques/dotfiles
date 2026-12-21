_zz() { compadd -- ${(f)"$(zmx list --short 2>/dev/null)"}; }
compdef _zz zz

# Which session this shell lives in.
[[ -n $ZMX_SESSION ]] && RPROMPT="%F{8}$ZMX_SESSION%f"
