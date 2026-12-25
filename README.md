config
========================

Mainly dot files like .vimrc, .zshrc .gitconfig.
The repo includes KeyRemap4Macbook and daily Rakefile.


## Vim

```bash
$ git clone git@github.com:memerelics/vimdir.git ~/git/vimdir
$ cd ~ && ln -s ~/git/vimdir .vim
$ curl -fLo ~/.vim/autoload/plug.vim --create-dirs \
     https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim
```

Then exec vim and call `:PlugInstall`.


## Karabiner (karabiner-Elements)

`Karabiner` directory -> `~/.config/karabiner/`


## Ghostty

Symlink the files in `Ghostty` to where Ghostty looks for its config on macOS.
The config refers to the shader by a relative path, so both need a link.

```bash
$ ln -s "$(ghq root)"/github.com/thash/config/Ghostty/* \
     "$HOME/Library/Application Support/com.mitchellh.ghostty/"
```

The `global:` hotkey needs the Accessibility permission for Ghostty.


TODO
====================================

* merge vimdir


Tips
====================================

how to change commiter/author of old commits

```
$ git config user.name "memerelics"
$ git config user.email "xxxxxxxxxxxxxxxxx@gmail.com"

$ cat .git/config

$ git rebase -i <earlier commit>

// if --amend without --author, only commiter information will be changed.
$ git commit --amend --author="memerelics <xxxxxxxxxxxxxxxxx@gmail.com>"
$ git rebase --continue
```

