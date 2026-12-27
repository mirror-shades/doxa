#!/bin/sh
# Install a Doxa release on Linux (x64 or arm64), for the current user:
#
#   curl -fsSL https://raw.githubusercontent.com/mirror-shades/doxa/master/scripts/install.sh | sh
#
# To choose the version, put DOXA_VERSION=0.5.0 before `sh`. Without it this
# takes the latest release, or the newest prerelease while no release has an
# archive this script can install.
#
# Each version goes in its own directory, ~/.local/share/doxa/<version>, and
# ~/.local/bin/doxa links to the one installed last. DOXA_INSTALL_DIR and
# DOXA_BIN_DIR replace those two directories. Nothing else is changed: no sudo,
# and no edits to shell profiles. To uninstall, delete the link and the
# directory.

set -eu
unset CDPATH

repo=mirror-shades/doxa
releases=https://github.com/$repo/releases
staging=

fail() {
    printf 'doxa install: %s\n' "$1" >&2
    exit 1
}

have() {
    command -v "$1" >/dev/null 2>&1
}

# fetch <url> <file>
fetch() {
    if have curl; then
        curl -fsSL --proto '=https' --retry 3 -o "$2" "$1"
    else
        wget -q -O "$2" "$1"
    fi
}

# The version of the first archive for `target` that the GitHub API answer in
# <file> lists. GitHub lists the newest release first.
listed_version() {
    grep -o "/releases/download/v[^/\"]*/doxa-[^/\"]*-$target\.tar\.gz" "$1" |
        sed -n '1s|^/releases/download/v\([^/]*\)/.*|\1|p'
}

find_version() {
    api=https://api.github.com/repos/$repo/releases
    # "latest" is never a prerelease, and there may be none.
    if fetch "$api/latest" "$staging/latest" 2>/dev/null; then
        version=$(listed_version "$staging/latest")
    fi
    if [ -z "$version" ]; then
        fetch "$api?per_page=100" "$staging/all" ||
            fail "could not list the releases; set DOXA_VERSION to one from $releases"
        version=$(listed_version "$staging/all")
    fi
    [ -n "$version" ] || fail "no release has an archive for $target yet; see $releases"
}

# Everything is in functions so that a download cut short runs nothing.
main() {
    [ "$(uname -s)" = Linux ] ||
        fail "this script is for Linux; other systems' archives are at $releases"
    case $(uname -m) in
        x86_64 | amd64) target=linux-x64 ;;
        aarch64 | arm64) target=linux-arm64 ;;
        *) fail "there is no build for $(uname -m), only x86_64 and aarch64" ;;
    esac
    # musl's ldd names itself on stderr and fails; glibc's has no "musl" in it.
    if (ldd --version 2>&1 || true) | grep -qi musl; then
        fail "Doxa's Linux builds need glibc, and this system uses musl"
    fi
    have curl || have wget || fail "curl or wget is needed"
    for tool in awk tar gzip sha256sum; do
        have "$tool" || fail "$tool is needed"
    done

    if [ -z "${DOXA_INSTALL_DIR:-}" ] || [ -z "${DOXA_BIN_DIR:-}" ]; then
        [ -n "${HOME:-}" ] || fail "HOME is not set; set DOXA_INSTALL_DIR and DOXA_BIN_DIR"
    fi
    root=${DOXA_INSTALL_DIR:-${XDG_DATA_HOME:-$HOME/.local/share}/doxa}
    bin=${DOXA_BIN_DIR:-$HOME/.local/bin}
    mkdir -p "$root" "$bin" || fail "could not create $root and $bin"
    # Absolute, because the link holds the path.
    root=$(cd "$root" && pwd)
    bin=$(cd "$bin" && pwd)
    link=$bin/doxa

    # Replace only a link this script made.
    if [ -e "$link" ] || [ -L "$link" ]; then
        case $(readlink "$link" || true) in
            "$root"/*) ;;
            *) fail "$link is not from this script; move it, or set DOXA_BIN_DIR" ;;
        esac
    fi

    # In $root, so that the finished install is moved into place in one step.
    staging=$(mktemp -d "$root/.install.XXXXXX")
    trap 'rm -rf "$staging"' EXIT
    trap 'exit 1' HUP INT TERM

    version=${DOXA_VERSION:-}
    version=${version#v}
    [ -n "$version" ] || find_version
    case $version in
        [0-9]*) ;;
        *) fail "\"$version\" is not a version such as 0.5.0" ;;
    esac
    case $version in
        *[!0-9A-Za-z.-]*) fail "\"$version\" is not a version such as 0.5.0" ;;
    esac

    dest=$root/$version
    if [ -e "$dest" ]; then
        [ "$("$dest/bin/doxa" --version 2>/dev/null)" = "$version" ] ||
            fail "$dest exists but does not run; delete it and try again"
        echo "Doxa $version is already in $dest"
    else
        name=doxa-$version-$target
        echo "Downloading $name.tar.gz"
        fetch "$releases/download/v$version/SHA256SUMS" "$staging/SHA256SUMS" ||
            fail "could not download the checksums of $version; is it at $releases?"
        fetch "$releases/download/v$version/$name.tar.gz" "$staging/$name.tar.gz" ||
            fail "could not download $name.tar.gz"
        # Exactly this archive's line, in sha256sum's text or binary form.
        awk -v file="$name.tar.gz" '$2 == file || $2 == "*" file' \
            "$staging/SHA256SUMS" >"$staging/sum"
        [ -s "$staging/sum" ] || fail "SHA256SUMS does not list $name.tar.gz"
        (cd "$staging" && sha256sum -c sum >/dev/null) ||
            fail "$name.tar.gz does not match its checksum"

        # -o: files belong to whoever installs, also for root.
        tar -xzof "$staging/$name.tar.gz" -C "$staging" ||
            fail "could not extract $name.tar.gz"
        [ "$("$staging/$name/bin/doxa" --version)" = "$version" ] ||
            fail "the downloaded compiler does not run on this system"
        mv "$staging/$name" "$dest"
        echo "Installed Doxa $version in $dest"
    fi

    ln -sf "$dest/bin/doxa" "$link"

    if [ "$(command -v doxa || true)" = "$link" ]; then
        echo "Run: doxa --help"
        return
    fi
    case :${PATH:-}: in
        *:"$bin":*) echo "Another doxa comes before $link on PATH" ;;
        *)
            echo "$bin is not on PATH. Add this line to your shell's profile:"
            # shellcheck disable=SC2016 # $PATH is for the profile to expand.
            printf '  export PATH="%s:$PATH"\n' "$bin"
            ;;
    esac
}

main
