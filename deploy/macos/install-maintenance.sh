#!/bin/bash
# Install a separate maintenance command so checks survive an app redeployment.
set -euo pipefail
umask 077

repository=$(cd "$(dirname "$0")/../.." && pwd)
application="$HOME/Library/Application Support/video-puller"
bin="$application/bin"
maintenance="$application/maintenance"

if [[ ! -d "$application" || -L "$application" || -L "$bin" || -L "$maintenance" ]]; then
  printf '%s\n' 'A regular Video Puller installation is required.' >&2
  exit 1
fi
mkdir -p "$bin" "$maintenance"

cd "$repository"
gleam export erlang-shipment
bundle=$(mktemp -d "$maintenance/shipment.XXXXXXXX")
cp -R build/erlang-shipment/. "$bundle/"
launcher=$(mktemp "$bin/.video-puller-maintenance.XXXXXXXX")
{
  printf '%s\n' '#!/bin/bash' 'set -euo pipefail'
  printf 'shipment=%q\n' "$bundle"
  cat <<'LAUNCHER'
export PATH="/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin:$PATH"
export ERL_CRASH_DUMP=/dev/null
export TMPDIR=/tmp
exec erl +S 1:1 +SDcpu 1 +SDio 1 -noshell -pa "$shipment"/*/ebin \
    -s macos_maintenance_cli main -s init stop -extra "$@"
LAUNCHER
} > "$launcher"
chmod 700 "$launcher"
mv -f "$launcher" "$bin/video-puller-maintenance"
printf 'Installed %s\n' "$bin/video-puller-maintenance"
