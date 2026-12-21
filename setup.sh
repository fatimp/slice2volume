#!/bin/sh
# Installs everything needed to build slice2volume: system packages, qlot, and
# the Lisp libraries pinned in qlfile.lock. Safe to re-run.
set -eu
cd "$(dirname "$0")"

setup_macos() {
    command -v brew >/dev/null || fail "Homebrew is required, see https://brew.sh"

    echo "==> Installing Homebrew packages (installed ones are skipped)"
    for package in sbcl openssl@3 fftw openblas gtk4 gobject-introspection; do
        brew list "$package" >/dev/null 2>&1 || brew install "$package"
    done

    install_qlot

    echo "==> Installing the project's Lisp libraries (with openssl@3)"
    # qlot cannot use OpenSSL 4 yet (https://github.com/fukamachi/qlot/issues/363),
    # so hand it an sbcl that loads openssl@3. The variable has to be set inside
    # this wrapper: macOS drops DYLD_* variables when it starts a shell script
    # such as qlot.
    wrapper_dir=$(mktemp -d)
    cat > "$wrapper_dir/sbcl" <<EOF
#!/bin/sh
DYLD_LIBRARY_PATH="$(brew --prefix openssl@3)/lib" exec "$(command -v sbcl)" "\$@"
EOF
    chmod +x "$wrapper_dir/sbcl"
    PATH="$wrapper_dir:$PATH" qlot install
    rm -r "$wrapper_dir"
}

setup_arch() {
    echo "==> Installing pacman packages"
    # openssl-3: qlot cannot use OpenSSL 4 yet (see setup_macos).
    sudo pacman -S --needed sbcl git base-devel openssl-3 fftw openblas gtk4 gobject-introspection

    install_qlot

    echo "==> Installing the project's Lisp libraries"
    qlot install
}

setup_debian() {
    echo "==> Installing apt packages"
    sudo apt-get update
    sudo apt-get install -y sbcl git curl bzip2 build-essential libssl-dev \
        libfftw3-double3 libfftw3-single3 libopenblas-openmp-dev liblapacke-dev \
        gir1.2-gtk-4.0 libgirepository-1.0-1

    install_sbcl
    install_qlot

    echo "==> Installing the project's Lisp libraries"
    qlot install
}

install_qlot() {
    export PATH="$HOME/.qlot/bin:$PATH"
    if command -v qlot >/dev/null; then
        echo "==> qlot is already installed: $(command -v qlot)"
        return
    fi
    echo "==> Installing qlot into ~/.qlot/bin"
    installer=$(curl -fsSL https://qlot.tech/installer)
    printf '%s\n' "$installer" | QLOT_BIN_DIR="$HOME/.qlot/bin" sh
}

install_sbcl() (
    version=$(sbcl --version | cut -d' ' -f2)
    if [ "$(printf '%s\n' 2.6.1 "$version" | sort -V | head -1)" = 2.6.1 ]; then
        echo "==> SBCL $version is new enough"
        exit
    fi
    echo "==> SBCL $version is too old for cl-fftw (needs 2.6.1), installing 2.6.11 into /usr/local"
    release=sbcl-2.6.11-x86-64-linux
    cd "$(mktemp -d)"
    curl -fsSL "https://downloads.sourceforge.net/project/sbcl/sbcl/2.6.11/$release-binary.tar.bz2" | bunzip2 > "$release.tar"
    echo "3ab3d1e445674b19f312c040181f626427cb3f12418511bb933b966c01e830db  $release.tar" | sha256sum -c -
    tar xf "$release.tar"
    cd "$release"
    sudo sh install.sh
)

fail() {
    echo "setup.sh: $*" >&2
    exit 1
}

trap '[ $? -eq 0 ] || echo "==> Setup failed, see the error above." >&2' EXIT

[ "$(id -u)" -ne 0 ] || fail "run this as your normal user; it asks for sudo when it needs it"

if [ "$(uname -s)" = Darwin ]; then
    setup_macos
elif command -v pacman >/dev/null; then
    setup_arch
elif command -v apt-get >/dev/null; then
    setup_debian
else
    fail "unsupported system (no Homebrew, pacman or apt-get)"
fi

echo "==> Done. Build with: make"
