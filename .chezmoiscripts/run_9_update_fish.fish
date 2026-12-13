#!/usr/bin/fish

# cleanup unmanaged files
for f in $(chezmoi unmanaged ~/.config/fish/conf.d)
    if [ "$(basename $f)" != "mise.fish" ]
        rm $f
    end
end

# update plugins
fisher update
exit 0 # smack all error
