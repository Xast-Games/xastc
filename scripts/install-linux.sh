#!/usr/bin/env bash
# Installs xastc for the current user, or reinstalls it over an existing install.
#
#   scripts/install-linux.sh              build and (re)install
#   scripts/install-linux.sh --dev        the same, but Std and the sources of Flecs are links to this repo, so edits to std/ apply at once
#   scripts/install-linux.sh --uninstall  remove an install
#
# Installs (no root needed):
#   ~/.local/share/xastc/bin/xastc        the compiler (cabal build -O2)
#   ~/.local/share/xastc/std/             Std, where xastc looks for it
#   ~/.local/share/xastc/flecs/           Flecs from vendor/flecs, compiled for debug and release builds (xastc flecs),
#                                         which programs with [app] are linked with
#   ~/.local/bin/xastc                    a link to the compiler
#
# Building needs cabal and GHC, and compiling Flecs needs gcc. --flecs DIR or XAST_FLECS picks another Flecs.
# A previous install is removed completely before the new one takes its place.
set -euo pipefail

APP_ID="xastc"
APP_NAME="xastc"

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
APP_DIR="$DATA_HOME/$APP_ID"
BIN_LINK="$HOME/.local/bin/$APP_ID"
STAGE_DIR="$APP_DIR.new"

say()  { printf '==> %s\n' "$*"; }
warn() { printf 'warning: %s\n' "$*" >&2; }
die()  { printf 'error: %s\n' "$*" >&2; exit 1; }

# Only ever delete a folder that holds this app's compiler or Std, never an unrelated one.
check_app_dir() {
    [ ! -e "$APP_DIR" ] || [ -x "$APP_DIR/bin/$APP_ID" ] || [ -f "$APP_DIR/std/xast.toml" ] \
        || die "$APP_DIR exists but is not a $APP_NAME install; not touching it"
}

remove_app_dir() {
    check_app_dir
    rm -rf "$APP_DIR"
}

remove_bin_link() {
    if [ -L "$BIN_LINK" ]; then
        rm -f "$BIN_LINK"
    elif [ -e "$BIN_LINK" ]; then
        warn "$BIN_LINK is not a link made by this script; left as it is"
    fi
}

uninstall() {
    say "Removing $APP_NAME"
    remove_app_dir
    rm -rf "$STAGE_DIR"
    remove_bin_link
    say "Removed"
}

# Compiles Flecs once, in the install, so that a program does not compile it into its build/.
compile_flecs() {
    say "Compiling Flecs for debug and release builds"
    "$STAGE_DIR/bin/$APP_ID" flecs --flecs "$STAGE_DIR/flecs" \
        || warn "could not compile Flecs; a program will compile it into its build/ instead"
}

check_cabal() {
    command -v cabal >/dev/null || die "cabal is needed to build $APP_NAME"
}

install() {
    check_cabal
    check_app_dir

    # Build before touching the old install, so a failed build leaves it working.
    say "Building"
    (cd "$REPO" && cabal build -v0 -O2 exe:xastc)
    local built
    built="$(cd "$REPO" && cabal list-bin -O2 exe:xastc)"
    [ -x "$built" ] || die "build did not produce $built"

    rm -rf "$STAGE_DIR"
    mkdir -p "$STAGE_DIR/bin"
    cp "$built" "$STAGE_DIR/bin/$APP_ID"
    if $DEV; then
        ln -s "$REPO/std" "$STAGE_DIR/std"
        # links to the sources only, so the compiled Flecs stays out of the repo
        mkdir "$STAGE_DIR/flecs"
        for file in flecs.c flecs.h LICENSE; do
            ln -s "$REPO/vendor/flecs/$file" "$STAGE_DIR/flecs/$file"
        done
    else
        cp -r "$REPO/std" "$STAGE_DIR/std"
        cp -r "$REPO/vendor/flecs" "$STAGE_DIR/flecs"
    fi
    compile_flecs

    if [ -e "$APP_DIR" ]; then
        say "Replacing the existing install in $APP_DIR"
    else
        say "Installing to $APP_DIR"
    fi
    remove_app_dir
    mv "$STAGE_DIR" "$APP_DIR"

    mkdir -p "$(dirname "$BIN_LINK")"
    remove_bin_link
    [ -e "$BIN_LINK" ] || ln -s "$APP_DIR/bin/$APP_ID" "$BIN_LINK"

    if $DEV; then
        say "Installed, with Std and the sources of Flecs linked to $REPO. Run: $APP_ID"
    else
        say "Installed. Run: $APP_ID"
    fi
    case ":$PATH:" in
        *":$HOME/.local/bin:"*) ;;
        *) warn "$HOME/.local/bin is not on your PATH; run $APP_DIR/bin/$APP_ID or add it" ;;
    esac
}

ACTION="install"
DEV=false

while [ $# -gt 0 ]; do
    case "$1" in
        --uninstall) ACTION="uninstall" ;;
        --dev)       DEV=true ;;
        -h|--help)   ACTION="help" ;;
        *)           die "unknown option '$1' (use --help)" ;;
    esac
    shift
done

case "$ACTION" in
    install)   install ;;
    uninstall) uninstall ;;
    help)      sed -n '2,16p' "$0" | sed 's/^# \{0,1\}//' ;;
esac
