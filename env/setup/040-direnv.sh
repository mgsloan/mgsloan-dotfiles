#!/bin/bash -e

command -v direnv >/dev/null || {
  echo "Install public packages with freshen before enabling direnv." >&2
  exit 1
}

# shellcheck disable=SC2016 # evaluate the hook when Bash starts
hook='eval "$(direnv hook bash)"'
if [ ! -f "$HOME/.bashrc" ] || ! grep -Fqx "$hook" "$HOME/.bashrc"; then
  printf '\n%s\n' "$hook" >> "$HOME/.bashrc"
fi
