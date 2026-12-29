#!/usr/bin/env bash
# Ensure the local tramp-rpc-server binary is built and cached for the
# checked-out tramp-rpc revision. On Linux this installs the host's musl
# rustup target when missing; on macOS it also mirrors the binary into
# ~/.cache/emacs/tramp-rpc/ so Linux hosts can connect immediately.

set -euo pipefail

# shellcheck source=scripts/include.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" &>/dev/null && pwd)"/include.sh

OS="$(get_os)"
if [[ "$OS" == Windows ]]; then
    exit 0
fi

if ! qwhich cargo; then
    echo >&2 "Warning: Could not find \"cargo\" in your path, skipped tramp-rpc-server build"
    exit 0
fi

if [[ "$OS" == Linux ]] && qwhich rustup; then
    case "$(uname -m)" in
        x86_64) musl_target="x86_64-unknown-linux-musl" ;;
        aarch64|arm64) musl_target="aarch64-unknown-linux-musl" ;;
        *) musl_target="" ;;
    esac
    if [[ -n "$musl_target" ]]; then
        installed_targets="$(rustup target list --installed)"
        if ! grep -qx "$musl_target" <<<"$installed_targets"; then
            echo "Adding Rust target ${musl_target} for tramp-rpc-server..."
            rustup target add "$musl_target"
        fi
    fi
fi

TOPDIR="$(get_topdir)"
PATH="${TOPDIR}/bin:${PATH}"

result="$(emacs --batch -Q --eval "(progn
  (require 'package)
  (package-initialize)
  (unless (locate-library \"tramp-rpc\")
    (princ \"SKIP_MISSING\\n\")
    (kill-emacs 0))
  (setq tramp-rpc-deploy-git-build-policy 'build
        tramp-rpc-deploy-local-cache-directory
        (expand-file-name \"tramp-rpc\" user-emacs-directory))
  (require 'tramp-rpc)
  (let* ((arch (tramp-rpc-deploy--detect-local-arch))
         (vec (tramp-dissect-file-name \"/rpc:localhost:/tmp\"))
         (tramp-rpc-deploy--plan (tramp-rpc-deploy-plan vec t nil))
         (bin (tramp-rpc-deploy--ensure-local-binary arch))
         (id (tramp-rpc-deploy-plan-binary-id tramp-rpc-deploy--plan)))
    (princ (format \"TRAMP_RPC_BIN=%s\\nTRAMP_RPC_ID=%s\\n\" bin id))))" 2>&1)"

echo "$result" | grep -v -E '^(Loading |TRAMP_RPC_)' || true

if grep -q '^SKIP_MISSING$' <<<"$result"; then
    exit 0
fi

bin_path="$(sed -n 's/^TRAMP_RPC_BIN=//p' <<<"$result" | tail -n 1)"
bin_id="$(sed -n 's/^TRAMP_RPC_ID=//p' <<<"$result" | tail -n 1)"

if [[ "$OS" == macOS && -n "$bin_path" && -f "$bin_path" && -n "$bin_id" ]]; then
    remote_dir="${HOME}/.cache/emacs/tramp-rpc"
    remote_bin="${remote_dir}/tramp-rpc-server-${bin_id}"
    mkdir -p "$remote_dir"
    cp -f "$bin_path" "$remote_bin"
    chmod +x "$remote_bin"
    echo "Mirrored tramp-rpc-server to ${remote_bin}"
fi
