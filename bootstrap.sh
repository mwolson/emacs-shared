#!/bin/bash

. "$(cd "$(dirname "${BASH_SOURCE[0]}")" &>/dev/null && pwd)"/scripts/include.sh

NOTICES=()
OS="$(get_os)"

function compile_check() {
    if ! qwhich "$1"; then
        notify "Warning: Could not find \"$1\" in your path, skipped compilation"
        BUILD=
    fi
}

function notify() {
    local text="$1"

    NOTICES+=("$1")
}

if [[ "$OS" == Windows ]]; then
    BIN_TPL=tpl/bin/windows
elif [[ "$OS" == macOS ]]; then
    BIN_TPL=tpl/bin/mac
else
    if grep "^Ubuntu" < /etc/issue > /dev/null 2>&1; then
        OS_VARIANT=Ubuntu
        BIN_TPL=tpl/bin/ubuntu
    else
        BIN_TPL=tpl/bin/linux
    fi
fi

BUILD=y
compile_check which
compile_check cmake
compile_check make
compile_check node
compile_check pnpm
if [[ $OS == Windows ]]; then
    compile_check ninja

    if ! uname_grep 'MINGW64_NT'; then
        # Symptom of building in Git Bash is that Emacs will crash when
        # trying to use magit
        notify "Warning: Cannot compile binaries unless you are in an MSYS2 MinGW 64-bit terminal, skipped compilation"
        BUILD=
    fi
fi

REQUIRED_EMACS_VERSION=31.1

# Set this environment variable to rebuild git-for-windows manpages;
# otherwise use pre-built ones
: ${BUILD_GIT_MANPAGES:=}

if [[ $OS == Windows ]]; then
    if ! qwhich emacs-${REQUIRED_EMACS_VERSION}; then
        PATH="/c/Program Files/Emacs/emacs-${REQUIRED_EMACS_VERSION}/bin":"$PATH"

        if ! qwhich emacs-${REQUIRED_EMACS_VERSION}; then
            echo >&2 "Error: Could not find \"emacs-${REQUIRED_EMACS_VERSION}\" in your path"
            exit 1
        fi
    fi
elif [[ $OS == macOS ]]; then
    if [[ !  -e /Applications/Emacs.app ]]; then
        echo >&2 "Error: Emacs does not seem to be installed in Applications"
        exit 1
    fi

    EMACS_CASK_PATTERN="/opt/homebrew/Caskroom/emacs-plus-app/${REQUIRED_EMACS_VERSION}-*/Emacs.app/Contents/MacOS/Emacs"
    EMACS_CASK_MATCHES=( $EMACS_CASK_PATTERN )

    if [[ ${#EMACS_CASK_MATCHES[@]} -eq 0 || ! -e "${EMACS_CASK_MATCHES[0]}" ]]; then
        echo >&2 "Error: Could not find Emacs Homebrew cask installation matching ${EMACS_CASK_PATTERN}"
        exit 1
    elif [[ ${#EMACS_CASK_MATCHES[@]} -gt 1 ]]; then
        echo >&2 "Error: Found multiple Emacs Homebrew cask installations matching ${EMACS_CASK_PATTERN}:"
        printf >&2 "  %s\n" "${EMACS_CASK_MATCHES[@]}"
        exit 1
    fi
elif [[ $OS_VARIANT == Ubuntu ]]; then
    if [[ ! -x /usr/local/bin/emacs ]]; then
        echo >&2 "Error: /usr/local/bin/emacs does not exist"
        exit 1
    fi
elif ! qwhich emacs; then
    echo >&2 "Error: Could not find \"emacs\" in your path"
    exit 1
fi

# Create bin directory
rm -fr bin
mkdir bin
cp tpl/bin/shared/* bin
cp "$BIN_TPL"/* bin

DESTDIR=$PWD
PATH="$PWD"/bin:"$PATH"

# Make sure we're using the recommended version of Emacs
EMACS_VERSION=$(emacs --batch -q --no-site-file --eval "(message \"%s\" emacs-version)" 2>&1)

if [[ z$EMACS_VERSION != z${REQUIRED_EMACS_VERSION}* ]]; then
    echo >&2 "Error: Your version of Emacs is \"$EMACS_VERSION\", but should be \"${REQUIRED_EMACS_VERSION}.x\""
    exit 1
fi

if ! qwhich make; then
    notify "Warning: Could not find \"make\" in your path, skipped compilation"
fi

if [[ $OS == Windows ]]; then
    if ! qwhich ninja; then
        notify "Warning: Could not find \"ninja\" in your path, skipped compilation"
    fi
fi

set -e

echo "OS      : $OS"
echo "BUILD   : $BUILD"
echo "BUILD_GIT_MANPAGES : $BUILD_GIT_MANPAGES"
echo "DESTDIR : $DESTDIR"

echo
git submodule init
git submodule sync
git submodule update --depth 1
cp tpl/extra/tree-sitter-swift/pnpm-workspace.yaml extra/tree-sitter-swift/

if [[ -n "$BUILD" ]]; then
    echo -e "\nInstalling pnpm dependencies..."
    pnpm install --silent
    echo "Installing pnpm dependencies...done"
    export PATH="$(get_topdir)/node_modules/.bin:$PATH"

    if ! qwhich tree-sitter; then
        echo >&2 "Error: Could not find \"tree-sitter\" in node_modules/.bin after pnpm install"
        exit 1
    fi
fi

echo
emacs_script "$(get_topdir)"/scripts/install-packages.el

set_treesit_dir

qpushd share/man
git submodule init
git submodule update --depth 1
qpopd

if [[ -n "$BUILD_GIT_MANPAGES" ]]; then
    qpushd extra/git
    git submodule init
    git submodule update --depth 1

    # check this for most up-to-date path:
    # https://packages.msys2.org/package/docbook-xsl?repo=msys&variant=x86_64
    xmlcatalog --noout \
      --add rewriteURI \
      http://docbook.sourceforge.net/release/xsl/current \
      /ucrt64/share/xml/docbook/xsl-stylesheets-1.79.2 \
      /etc/xml/catalog

    # check this for most up-to-date path:
    # https://packages.msys2.org/package/docbook-xml?repo=msys&variant=x86_64
    xmlcatalog --noout \
      --add rewriteURI \
      http://www.oasis-open.org/docbook/xml/4.5/xsl/current \
      /ucrt64/share/xml/docbook/xml-dtd-4.5 \
      /etc/xml/catalog
    xmlcatalog --noout \
      --add rewriteURI \
      http://www.oasis-open.org/docbook/xml/4.5 \
      /ucrt64/share/xml/docbook/xml-dtd-4.5 \
      /etc/xml/catalog

    # see also end of INSTALL doc at
    # https://github.com/git-for-windows/git/blob/main/INSTALL#L229
    make prefix=$DESTDIR install-man

    notify "Built manpages, make sure to check them in"
    qpopd
fi

update_submodule extra/emacs

if [[ -n "$BUILD" ]]; then
    echo -e "\nBuilding tree-sitter modules..."
    "$(get_topdir)"/scripts/install-treesit-grammar.sh \
        markdown "" "tree-sitter-markdown/src"

    "$(get_topdir)"/scripts/install-treesit-grammar.sh \
        markdown-inline markdown "tree-sitter-markdown-inline/src"

    "$(get_topdir)"/scripts/install-treesit-grammar.sh \
        tsx typescript "tsx/src"

    "$(get_topdir)"/scripts/install-treesit-grammar.sh \
        typescript "" "typescript/src"

    tree_sitter_modules="
        astro bash c c-sharp clojure cpp css dockerfile elixir erlang go gomod
        graphql heex html java javascript jsdoc json kdl kotlin mermaid nix prisma
        python regex rust svelte toml vue yaml zig
    "
    <<< $tree_sitter_modules xargs -P4 -n1 \
        "$(get_topdir)"/scripts/install-treesit-grammar.sh

    "$(get_topdir)"/scripts/install-treesit-grammar.sh swift "" "" generate
    echo "Building tree-sitter modules...done"
else
    notify "Warning: tree-sitter modules will not be built, some major modes will not work"
fi

echo
native_comp_all

if [[ "$OS" != Windows ]]; then
    if qwhich cargo; then
        echo
        "$(get_topdir)"/scripts/build-tramp-rpc.sh
    else
        notify "Warning: Could not find \"cargo\" in your path, skipped tramp-rpc-server build"
    fi
fi

for idx in ${!NOTICES[@]}; do
    echo -e >&2 "\n${NOTICES[$idx]}"
done

echo -e >&2 "\nBootstrap complete! Your Emacs is ready for use."
