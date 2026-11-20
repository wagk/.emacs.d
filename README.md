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
LDFLAGS="-fuse-ld=mold"
CFLAGS="-g3 -O3 -march=native" ./configure \
      --with-native-compilation            \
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
A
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

## MacOS

```zsh
./autogen.sh
CFLAGS="-g3 -O3 -march=native" \
CPPFLAGS="-I/opt/homebrew/include" LDFLAGS="-L/opt/homebrew/lib" \
./configure --with-native-compilation --with-xpm=ifavailable --with-tree-sitter \
  --with-file-notification=kqueue --with-libgmp --without-compress-install \
  --enable-link-time-optimization --disable-gc-mark-trace --with-mps
gmake -j$(sysctl -n hw.ncpu)
```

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

# TODO

- [ ] `consult-*` functions are not correctly adding themselves to the evil jump list

# Daemon
```sh
arch -arm64 emacs --daemon
emacsclient -a "" -c "SOME FILENAME"
```


## snippets

```elisp
;; backup TODO.org and maybe local.el. We run this in emacs because it
;; seemed the most expedient, but maybe not the best solution.
(defun --backup-todo-file ()
  (unless (file-exists-p (expand-file-name "~/TODO.org")) (user-error "~/TODO.org not found"))
  (unless (file-directory-p (expand-file-name "~/repos/backups")) (user-error "backups repo not found"))
  (unless (executable-find "jj") (user-error "jj executable not found"))

  ;; copy files here

  ;; don't update master if there's nothing to update master with.
  (let* ((default-directory (expand-file-name "~/repos/backups/"))
         (cmd (format "[ -z \"$(jj diff --summary)\" ] || { jj commit -m %s && jj bookmark set master -r @- && jj git push --bookmark master; }"
                      (shell-quote-argument (format-time-string "%FT%H%M")))))
    (set-process-sentinel
     (start-process-shell-command "*file-backups*" "*file-backups*" cmd)
     (lambda (proc _change)
       (let ((proc-status (process-status proc))
             (proc-status-code (process-exit-status proc)))
         (cond
          ((and (eq proc-status 'exit) (zerop proc-status-code)) nil)
          ((eq proc-status 'exit) (message "backup exited abnormally with %d" proc-status-code))
          ((eq proc-status 'signal) (message "backup received signal %d" proc-status-code))))))))

(defvar --my-todo-backup-timer nil)
(setq --my-todo-backup-timer
      (prog2
          (when (timerp --my-todo-backup-timer) (cancel-timer --my-todo-backup-timer))
          (run-at-time t (* 60 1) #'--backup-todo-file)
        (message "registered todo backup timer")))
```
