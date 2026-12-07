# README

## Windows Pretest

https://alpha.gnu.org/gnu/emacs/pretest/windows/

## Building Windows with Native Compilation

I actually haven't actually tried this so I don't really know whether
this works.

https://gist.github.com/nauhygon/f3b44f51b34e89bc54f8

## Security Tokens
If you find yourself somehow magically using a security token, you can
disable it by running

```
git config commit.gpgsign false
```

## `local.el`

We define a `local.el` to store local links

-   Do not expect `local.el` to exist all the time
-   Do not expect `local.el` to define a consistent set of variables
-   Expect `local.el` to vary wildly in content throughout different
    machines
-   Basically don't trust `local.el`. It is a necessary evil


[emacs-wsl]: https://github.com/hubisan/emacs-wsl

## Linux
Edit `/etc/apt/sources.list` to comment back in `deb-src` lines.
Then `sudo apt update`.

``` shell
sudo apt build-dep emacs
```

``` shell
# depends on which version of gcc is installed
sudo apt install autoconf build-essential texinfo libx11-dev \
     libmagick++-dev                                         \
     libsqlite3-dev                                          \
     libgccjit0 libgccjit-11-dev                             \
     libtree-sitter-dev                                      \
     gnutls-bin                                              \
     libxft-dev                                              \
     libwebp-dev
```

Note we are currently building from source from the `feature/igc3`
branch of the emacs source.

``` shell
LDFLAGS="-fuse-ld=mold" \
CFLAGS="-g3 -O3 -march=native" ./configure \
      --with-native-compilation=aot        \
      --with-xpm=ifavailable               \
      --with-tree-sitter                   \
      --with-file-notification=inotify     \
      --with-libgmp                        \
      --with-imagemagick                   \
      --without-included-regex             \
      --without-compress-install           \
      --enable-link-time-optimization      \
      --disable-gc-mark-trace              \
      --with-gnutls                        \
      --with-mps
```

If you are installing in a place without root access consider
providing a `--prefix`.

If `mold` is available _append_ to `LDFLAGS` the flag
`"-fuse-ld=mold"`, if it isn't already.

See [this link][compiling-emacs] for more information.

[compiling-emacs]: https://www.jamescherti.com/compiling-emacs/
We would normally also use `--with-tree-sitter` if it's `libtree-sitter-dev` is
present.

``` shell
make -j $(nproc) -l $(nproc --ignore=1)
sudo make install
```

### WSL2
There's [an issue][wsl-glitch] currently where windows look weird.

Workaround:
- Create a `~/.wslgconfig` with
``` ini
[system-distro-env]
;disable GPU in system-distro
LIBGL_ALWAYS_SOFTWARE=1
```

[wsl-glitch]: https://github.com/microsoft/wslg/issues/1148

## Emacs-Plus
on macos (here the M1 specifically) [issue](https://github.com/d12frosted/homebrew-emacs-plus/issues/485#issuecomment-1230545946)
```
# Optional step
brew uninstall emacs-plus
```

(Alternatively, use `reinstall`)
```bash
LIBRARY_PATH="$(brew --prefix)/lib" brew install \
            --debug                              \
            -v emacs-plus@30                     \
            --with-mailutils                     \
            --with-imagemagick                   \
            --with-native-comp                   \
            --with-xwidgets                      \
            --with-poll
```

There might be a problem with the install.

Verify if running [`make bootstrap`][make-bootstrap] makes sense here.

[make-bootstrap]: https://lists.gnu.org/r/bug-gnu-emacs/2021-01/msg00051.html

## MacOS

For MacOS we use Homebrew and would need to expose the Homebrew lib path:

```zsh
CPPFLAGS="-I$(brew --prefix)/include" \
LDFLAGS="-L$(brew --prefix)/lib" \
CFLAGS="-g3 -O3 -march=native" ./configure \
      --with-native-compilation=aot        \
      --with-xpm=ifavailable               \
      --with-tree-sitter                   \
      --with-libgmp                        \
      --with-imagemagick                   \
      --without-compress-install           \
      --disable-gc-mark-trace              \
      --with-gnutls                        \
      --with-mps
```

Then we have to assemble the `.app` and move it into `Applications`

```zsh
gmake -j$(sysctl -n hw.ncpu) install
rsync -a --delete nextstep/Emacs.app/ /Applications/Emacs.app/
```


# TODO

- [ ] `consult-*` functions are not correctly adding themselves to the evil jump list

# Daemon
```sh
arch -arm64 emacs --daemon
emacsclient -a "" -c "SOME FILENAME"
```
