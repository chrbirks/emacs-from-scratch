# Installing this configuration on Ubuntu 22.04

Result: Emacs 30.2 built from source against tree-sitter 0.25.10 (both under
`~/.local/opt`), this configuration in `~/.config/emacs-from-scratch` selected
through Chemacs2, with all packages, tree-sitter grammars and fonts installed.

Tested 2026-11-28 in a clean `ubuntu:22.04` container (apt step as root, all
other steps as an ordinary user) with config commit `46ef091`. Every command
below was run there. The parts that were not tested are marked **(untested)**.

Requirements:
- sudo for step 1 only.
- About 3 GB of disk: 0.9 GB for apt packages, 1.5 GB in your home directory.
  `~/src` (0.7 GB) can be deleted after step 4.
- 2 GB RAM is enough if step 8 is run exactly as written.
- About 10 minutes on a 16-CPU machine. On a 2-CPU VM, step 4 takes about
  5 minutes and step 8 takes about 18 minutes.

## 1. System packages

The packages come in three groups: build tools; the libraries Emacs is linked
against; and programs the configuration runs (`texinfo` for the package
manuals, `cmake` and `libtool-bin` for the vterm module). `libtree-sitter-dev`
is left out on purpose: Ubuntu's 0.20.3 cannot load the SystemVerilog and VHDL
grammars (ABI 15), so step 2 builds tree-sitter from source. Having it
installed does no harm, because steps 2 and 4 put the new library first.

```bash
sudo apt-get update
sudo apt-get install -y \
  build-essential git curl libgccjit-11-dev \
  libgtk-3-dev libgnutls28-dev libxml2-dev libsqlite3-dev libgif-dev \
  libwebp-dev librsvg2-dev libxpm-dev liblcms2-dev libsystemd-dev \
  libseccomp-dev libncurses-dev \
  texinfo cmake libtool-bin
```

On a minimal system this installs about 450 packages, which takes about a
minute. Dependencies bring in everything else the build uses, including
`pkg-config`, `gnupg`, `xz-utils`, `fontconfig`, and the cairo, harfbuzz,
jpeg, png, tiff, gmp, dbus, selinux and zlib headers.

## 2. tree-sitter 0.25.10

Emacs 30 needs tree-sitter 0.25.x. It does not compile against 0.26 or later.
`PREFIX` must be given to both `make` commands, because the `make` step writes
the prefix into `tree-sitter.pc`.

```bash
mkdir -p ~/src ~/.local/opt ~/.local/bin
git clone --depth 1 -b v0.25.10 https://github.com/tree-sitter/tree-sitter.git ~/src/tree-sitter-0.25.10
cd ~/src/tree-sitter-0.25.10
TS=$HOME/.local/opt/tree-sitter-0.25.10
make -j"$(nproc)" PREFIX="$TS" && make install PREFIX="$TS"
grep -E '^(prefix|Version)' "$TS/lib/pkgconfig/tree-sitter.pc"
```

Expected: `prefix=/home/<you>/.local/opt/tree-sitter-0.25.10` and
`Version: 0.25.10`. This takes a few seconds.

## 3. Download and verify Emacs 30.2

```bash
cd ~/src
curl -fLO https://ftp.gnu.org/gnu/emacs/emacs-30.2.tar.xz
curl -fLO https://ftp.gnu.org/gnu/emacs/emacs-30.2.tar.xz.sig
curl -fLO https://ftp.gnu.org/gnu/gnu-keyring.gpg
echo "b3f36f18a6dd2715713370166257de2fae01f9d38cfe878ced9b1e6ded5befd9  emacs-30.2.tar.xz" | sha256sum -c
gpg --homedir "$(mktemp -d)" --no-default-keyring --keyring "$PWD/gnu-keyring.gpg" \
    --verify emacs-30.2.tar.xz.sig emacs-30.2.tar.xz
tar -xJf emacs-30.2.tar.xz
```

Expected: `emacs-30.2.tar.xz: OK` and `Good signature from "Eli Zaretskii
<eliz@gnu.org>"`. The warning "This key is not certified with a trusted
signature" is normal, because the throwaway keyring has no trust settings.

## 4. Build and install Emacs

The rpath in `LDFLAGS` makes Emacs load `~/.local/opt/tree-sitter-0.25.10`
instead of Ubuntu's library.

```bash
TS=$HOME/.local/opt/tree-sitter-0.25.10
mkdir -p ~/src/emacs-30.2-build && cd ~/src/emacs-30.2-build
PKG_CONFIG_PATH=$TS/lib/pkgconfig LDFLAGS=-Wl,-rpath,$TS/lib \
  ../emacs-30.2/configure --prefix="$HOME/.local/opt/emacs-30.2-ts025" \
  --with-native-compilation --with-tree-sitter --with-modules \
  --with-x-toolkit=gtk3 --with-cairo --with-harfbuzz --with-sqlite3 \
  --with-gnutls --without-compress-install
make -j"$(nproc)"
make install
ln -sf ~/.local/opt/emacs-30.2-ts025/bin/emacs ~/.local/bin/emacs
ln -sf ~/.local/opt/emacs-30.2-ts025/bin/emacsclient ~/.local/bin/emacsclient
```

This takes about 1.5 minutes with 16 CPUs (configure 40 s), or about 5 minutes
with `make -j2`. With 16 jobs, `make` used up to 730 MB of RAM. On a machine
with little RAM, use `-j2`.

Ubuntu's `~/.profile` puts `~/.local/bin` on `PATH` at login once the
directory exists. Log out and back in once. Until then, the `export` below
does the same for the current shell.

```bash
export PATH="$HOME/.local/bin:$PATH"
emacs --version | head -1
emacs -Q --batch --eval '(princ (format "abi=%s native=%s modules=%s\n%s\n" (treesit-library-abi-version) (native-comp-available-p) module-file-suffix system-configuration-features))'
ldd ~/.local/opt/emacs-30.2-ts025/bin/emacs | grep tree-sitter
```

Expected:
```text
GNU Emacs 30.2
abi=15 native=t modules=.so
CAIRO DBUS FREETYPE GIF GLIB GMP GNUTLS GSETTINGS HARFBUZZ JPEG LCMS2 LIBSELINUX LIBSYSTEMD LIBXML2 MODULES NATIVE_COMP NOTIFY INOTIFY PDUMPER PNG RSVG SECCOMP SOUND SQLITE3 THREADS TIFF TOOLKIT_SCROLL_BARS TREE_SITTER WEBP X11 XDBE XIM XINPUT2 XPM GTK3 ZLIB
	libtree-sitter.so.0.25 => /home/<you>/.local/opt/tree-sitter-0.25.10/lib/libtree-sitter.so.0.25 (...)
```

`abi=14`, or a `libtree-sitter.so.0` path under `/lib`, means Emacs was linked
against Ubuntu's library. In that case, check step 2 and redo step 4 in a
fresh build directory.

## 5. The configuration

```bash
git clone https://github.com/chrbirks/emacs-from-scratch.git ~/.config/emacs-from-scratch
```

## 6. Chemacs2

Chemacs2 in `~/.emacs.d` loads the profile given in `~/.emacs-profiles.el`.
First move any existing `~/.emacs`, `~/.emacs.el` or `~/.emacs.d` out of the
way, because Emacs would read those first.

```bash
git clone https://github.com/plexus/chemacs2.git ~/.emacs.d
cat > ~/.emacs-profiles.el <<'EOF'
(("default" . ((user-emacs-directory . "~/.config/emacs-from-scratch")
               (server-name . "scratch-emacs")
               (custom-file . "~/.config/emacs-from-scratch/custom.el"))))
EOF
```

To use the config without Chemacs2, run
`emacs --init-directory ~/.config/emacs-from-scratch` (untested).

## 7. Fonts

The config uses "MesloLGS Nerd Font Mono" (default and fixed-pitch) and
"Fira Code Nerd Font" (variable-pitch). fontconfig matches the second name to
the installed family "FiraCode Nerd Font".

```bash
mkdir -p ~/.local/share/fonts/nerd-fonts && cd ~/.local/share/fonts/nerd-fonts
curl -fLO https://github.com/ryanoasis/nerd-fonts/releases/download/v3.4.0/Meslo.tar.xz
curl -fLO https://github.com/ryanoasis/nerd-fonts/releases/download/v3.4.0/FiraCode.tar.xz
tar -xJf Meslo.tar.xz --wildcards 'MesloLGSNerdFontMono-*.ttf'
tar -xJf FiraCode.tar.xz --wildcards 'FiraCodeNerdFont-*.ttf'
rm Meslo.tar.xz FiraCode.tar.xz
fc-cache -f
fc-list : family | grep -E 'MesloLGS Nerd Font Mono|FiraCode Nerd Font' | sort -u
```

Expected: a `MesloLGS Nerd Font Mono` line and several `FiraCode Nerd Font`
lines, for example `FiraCode Nerd Font,FiraCode Nerd Font Light`.

## 8. First start: install the packages

Run this headless and let it finish. Do not start Emacs normally before then.

The `--eval` line matters. `early-init.el` turns garbage collection off until
every package is built, so the first install grows without limit. Without the
line it was killed by the OOM killer at 1.4 GB on a 1.8 GB VM, and at 21 GB on
a 31 GB machine. With the line, the peak is 350 MB, and the install also
finished in a container limited to 1 GB with no swap. The line applies to
this one run only and does not change the config.

```bash
cd ~/.config/emacs-from-scratch
emacs --init-directory="$PWD" --batch -l early-init.el \
  --eval '(setq gc-cons-threshold (* 128 1024 1024))' \
  -l init.el --eval '(elpaca-wait)'
```

Elpaca clones and builds 112 packages. This took 3.5 minutes on 16 CPUs and
18 minutes on a 2-CPU VM. The output is about 40 lines and has no errors. The
last lines are about recentf.

## 9. Fix the emacs-web-server collision and check the packages

Two packages come from repositories that are both named `emacs-web-server`. On
a fresh install, Elpaca gives the plain directory name to the wrong one, and
from the next start `web-server`, `simple-httpd`, `claude-code-ide` and
`org-roam-ui` fail. This happened in every fresh install tested. The script
renames the directory and deletes the two stale builds. Running it when the
collision did not occur is harmless (also tested).

```bash
cd ~/.config/emacs-from-scratch
./fix-elpaca-web-server.sh
emacs --init-directory="$PWD" --batch -l early-init.el -l init.el --eval '(progn (elpaca-wait) (message "packages: %d, not finished: %S" (length (elpaca--queued)) (mapcar (lambda (q) (car q)) (seq-remove (lambda (q) (eq (elpaca<-status (cdr q)) (quote finished))) (elpaca--queued)))))'
```

Expected, as the last line: `packages: 112, not finished: nil`. That run also
rebuilds the two packages. Without the script, the line ends in
`(web-server simple-httpd claude-code-ide org-roam-ui)`.

## 10. Tree-sitter grammars

This builds the 15 grammars in `lisp/efs-treesit.el` (pinned to release tags)
and the PSL grammar into `~/.config/emacs-from-scratch/tree-sitter/`. It takes
about 25 seconds. Compiling the SystemVerilog grammar needs about 650 MB of
RAM.

```bash
cd ~/.config/emacs-from-scratch
emacs --init-directory="$PWD" --batch -l early-init.el -l init.el --eval '(progn (elpaca-wait) (efs-install-tree-sitter-grammars) (psl-ts-mode-install-grammar) (efs-list-tree-sitter-grammars))'
```

Expected, as the last two lines:
```text
Available grammars: bash, elisp, go, javascript, json, make, markdown, python, rust, toml, typescript, tsx, systemverilog, vhdl, yaml
Missing grammars: 
```

Inside a running Emacs, the same commands are `M-x
efs-install-tree-sitter-grammars`, `M-x psl-ts-mode-install-grammar` and
`M-x efs-list-tree-sitter-grammars`. Restart Emacs afterwards.

## 11. Icon fonts

```bash
cd ~/.config/emacs-from-scratch
emacs --init-directory="$PWD" --batch -l early-init.el -l init.el --eval '(progn (elpaca-wait) (all-the-icons-install-fonts t) (nerd-icons-install-fonts t))'
```

Expected: ``Successfully installed `all-the-icons' fonts`` and
``Successfully installed `nerd-icons' fonts``. These are the same as
`M-x all-the-icons-install-fonts` and `M-x nerd-icons-install-fonts`.

## 12. vterm module

Without this step, the first `SPC '` asks whether to compile the module.
Answering `y` does the same thing.

```bash
cd ~/.config/emacs-from-scratch
emacs --init-directory="$PWD" --batch -l early-init.el -l init.el --eval '(progn (elpaca-wait) (setq vterm-always-compile-module t) (require (quote vterm)) (message "vterm module: %s" (locate-library "vterm-module")))'
```

Expected: ``Compilation of `emacs-libvterm' module succeeded`` and
`vterm module: .../elpaca/builds/vterm/vterm-module.so`. This takes a few
seconds.

## 13. Start Emacs

Run `emacs &` from a terminal in your graphical session.

- Init takes about 1 second. The theme is spacemacs-dark, and `*Warnings*` has
  no font warning.
- `M-: user-emacs-directory` returns `"~/.config/emacs-from-scratch/"`, which
  confirms that Chemacs2 works.
- `.py`, `.vhd` and `.sv` files open in `python-ts-mode`, `vhdl-ts-mode` and
  `verilog-ts-mode`.
- The first graphical sessions native-compile the packages in the background
  into `var/eln-cache/`: about 180 files in the first 90 seconds, with high
  CPU use for a few minutes. Compiler warnings go to `*Warnings*` without
  popping up, and they are harmless.

These points were checked in a graphical session under Xvfb with a script.
Using it interactively at a real desktop (key presses, `SPC '`) is
**untested** on a fresh machine.

## Optional external programs

The config uses these programs if they are present, but it starts without
them.

| Program | Used for | How to get it | Tested |
|---|---|---|---|
| `rg` | `SPC s p`, consult-ripgrep, rg.el | `sudo apt install ripgrep` (13.0.0) | installs; not used |
| `direnv` | envrc | `sudo apt install direnv` (2.25.2) | installs; not used |
| `ghdl` | flycheck VHDL checker; the config hard-codes `/usr/bin/ghdl` | `sudo apt install ghdl` (1.0.0, gives `/usr/bin/ghdl`) | installs; flycheck warning gone |
| `verilator` | flycheck Verilog checker | `sudo apt install verilator` (4.038) | installs; flycheck warning gone |
| `verible-verilog-ls`, `verible-verilog-format` | Verilog LSP, `SPC = =` | static tarball from github.com/chipsalliance/verible releases; put `bin/` on `PATH` | **untested** |
| `vhdl_ls`, `vhdl_lang` | VHDL LSP; `vhdl_lang --format` for `SPC = =` | zip from github.com/VHDL-LS/rust_hdl releases; put `bin/` on `PATH` | **untested** |
| `pyright-langserver` | lsp-pyright | not in apt, and Ubuntu's nodejs 12 is too old; `sudo apt install python3-pip` (pip is not installed by default), then `pip install --user pyright` (downloads its own node) | **untested** |
| `claude` | claude-code-ide (`SPC a c`) | Claude Code native installer | **untested** |

## Known harmless messages

- `[yas] Check your yas-snippet-dirs: ~/etc/spacemacs.d/... is not a
  directory` (twice), followed by `Prepared just-in-time loading of snippets
  with some errors`. The config lists snippet directories that exist only on
  the original machine.
- `Ignoring unknown directive "TODO"` (also `"DEBUG"` and `"\\begin..."`) in
  `snippets/verilog-mode/module`, the first time a Verilog file is opened.
- `Error (use-package): vhdl-ext/:config: Can't use syntax checker vhdl-ghdl
  in this buffer`, and the same for `verilog-ext` with `verilog-verilator`.
  These appear when `ghdl` or `verilator` is not installed.
- `LSP :: The following servers support current file but do not have
  automatic installation`. This appears when the HDL language servers are not
  installed.

## Troubleshooting

- **`Warning (treesit): ... grammar ... (version-mismatch): 15`**: Emacs is
  using a libtree-sitter older than 0.25. Check the `abi=` and `ldd` output in
  step 4. `abi=14` means it was built against Ubuntu's 0.20.3. Redo steps 2
  and 4.
- **`Warning (efs-ui): Font "MesloLGS Nerd Font Mono" for face 'default' is
  not available, keeping the current font`** (and the same for fixed-pitch and
  "Fira Code Nerd Font"): the fonts from step 7 are missing. Check them with
  `fc-list` and restart Emacs.
- **First install killed, `Killed` or exit code 137, or the machine starts
  swapping heavily**: step 8 was run without the `--eval` line, or Emacs was
  started normally first. Run step 8 as written. Elpaca continues where it
  stopped.
- **`claude-code-ide` and `org-roam-ui` fail to load (`SPC a c` unbound), and
  `*elpaca-log*` shows `web-server`/`simple-httpd` failures such as
  "Non-existent source dir" or "Unable to find main elisp file"**: run
  `./fix-elpaca-web-server.sh` in the config directory and restart (step 9).
- **Errors when opening files during the first install**: wait until step 8
  has finished, then restart Emacs.
