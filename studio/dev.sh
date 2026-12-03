#!/usr/bin/env bash
# LiDAR Research Studio: development commands. Run from anywhere; paths resolve from this file.
#
#   studio/dev.sh setup        create the pinned R env (if missing) and install Playwright + Chromium
#   studio/dev.sh start [PORT] start the Studio (default port 8787; Ctrl-C to stop)
#   studio/dev.sh test         R unit + Shiny server tests
#   studio/dev.sh e2e [URL]    browser end-to-end test; with no URL it starts its own Studio on a spare port
#   studio/dev.sh check        test, then e2e
#   studio/dev.sh doctor       show which R env, Node and Playwright would be used
#
# Environment:
#   STUDIO_ENV        conda prefix holding R (default: an env named lidar-studio, else ./studio-env)
#   STUDIO_ENV_NAME   name used by setup and the default lookup (default: lidar-studio)
#   STUDIO_DATA_ROOT  passed through to the app (see studio/README.md)
#   STUDIO_E2E_PORT   port for the self-started e2e server (default 8790)
set -euo pipefail

STUDIO="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$STUDIO/.." && pwd)"
ENV_NAME="${STUDIO_ENV_NAME:-lidar-studio}"
E2E_PID=""  # global so the EXIT trap can still stop the self-started server after cmd_e2e returns

die() { echo "studio/dev.sh: $*" >&2; exit 1; }

platform() {
  case "$(uname -s)/$(uname -m)" in
    Darwin/arm64) echo osx-arm64 ;;
    Linux/x86_64) echo linux-64 ;;
    *) die "no lock file for $(uname -s)/$(uname -m); see studio/README.md" ;;
  esac
}

# A conda-family executable able to create the env (first found).
solver() {
  local c
  for c in mamba micromamba conda "$HOME/miniforge3/bin/mamba" "$HOME/miniforge3/bin/conda" \
           "$HOME/mambaforge/bin/mamba" "$HOME/miniconda3/bin/conda"; do
    if command -v "$c" >/dev/null 2>&1; then command -v "$c"; return 0; fi
  done
  return 1
}

# Prefix of the R env, or empty.
find_env() {
  if [ -n "${STUDIO_ENV:-}" ]; then echo "$STUDIO_ENV"; return 0; fi
  local base s
  for base in "${MAMBA_ROOT_PREFIX:-}" "${CONDA_EXE:+$(dirname "$(dirname "$CONDA_EXE")")}" \
              "$HOME/miniforge3" "$HOME/mambaforge" "$HOME/miniconda3" "$HOME/micromamba" "$HOME/.local/share/mamba"; do
    if [ -n "$base" ] && [ -x "$base/envs/$ENV_NAME/bin/Rscript" ]; then echo "$base/envs/$ENV_NAME"; return 0; fi
  done
  if s="$(solver)"; then
    base="$("$s" info --base 2>/dev/null || true)"
    if [ -n "$base" ] && [ -x "$base/envs/$ENV_NAME/bin/Rscript" ]; then echo "$base/envs/$ENV_NAME"; return 0; fi
  fi
  if [ -x "$REPO/studio-env/bin/Rscript" ]; then echo "$REPO/studio-env"; return 0; fi
  return 0
}

# Put the env's R first on PATH, with a UTF-8 locale that exists on this OS.
use_env() {
  local env; env="$(find_env)"
  [ -n "$env" ] && [ -x "$env/bin/Rscript" ] || die "R env '$ENV_NAME' not found. Run: studio/dev.sh setup (or set STUDIO_ENV)"
  export PATH="$env/bin:$PATH"
  if [ "$(uname -s)" = Darwin ]; then export LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8; else export LANG=C.UTF-8 LC_ALL=C.UTF-8; fi
}

need_playwright() {
  command -v node >/dev/null 2>&1 || die "node not found (Node >= 20 is needed for the browser test)"
  [ -d "$STUDIO/node_modules/playwright" ] || die "Playwright not installed. Run: studio/dev.sh setup"
}

wait_for() { # URL, seconds
  local i=0
  while [ "$i" -lt "$(( $2 * 2 ))" ]; do
    if curl -fs -o /dev/null "$1"; then return 0; fi
    sleep 0.5; i=$(( i + 1 ))
  done
  return 1
}

cmd_setup() {
  local lock env s
  lock="$STUDIO/environment/conda-$(platform).lock.txt"
  env="$(find_env)"
  if [ -n "$env" ] && [ -x "$env/bin/Rscript" ]; then
    echo "R env present: $env"
  else
    s="$(solver)" || die "no mamba/micromamba/conda found; install Miniforge first (see studio/README.md)"
    echo "Creating '$ENV_NAME' from $lock with $s"
    "$s" create -y -n "$ENV_NAME" --file "$lock"
  fi
  command -v npm >/dev/null 2>&1 || die "npm not found (Node >= 20 is needed for the browser test)"
  echo "Installing Playwright (pinned in studio/package-lock.json)"
  npm ci --prefix "$STUDIO" --no-audit --no-fund
  (cd "$STUDIO" && npx --no-install playwright install chromium)
  echo "Setup complete. Next: studio/dev.sh test && studio/dev.sh e2e"
}

cmd_start() {
  use_env
  local port="${1:-8787}"
  echo "LiDAR Research Studio on http://127.0.0.1:$port (Ctrl-C to stop)"
  cd "$REPO"
  exec Rscript -e "shiny::runApp('studio', host = '127.0.0.1', port = $port, launch.browser = FALSE)"
}

cmd_test() {
  use_env
  cd "$REPO"
  Rscript studio/tests/testthat.R
}

cmd_e2e() {
  need_playwright
  local url="${1:-}" out log
  out="$STUDIO/.dev-output/e2e-$(date +%Y%m%d-%H%M%S)"
  mkdir -p "$out"
  if [ -z "$url" ]; then
    use_env
    local port="${STUDIO_E2E_PORT:-8790}"
    url="http://127.0.0.1:$port"
    if curl -fs -o /dev/null "$url"; then die "port $port is already serving something; set STUDIO_E2E_PORT or pass a URL"; fi
    log="$out/server.log"
    (cd "$REPO" && exec Rscript -e "shiny::runApp('studio', host = '127.0.0.1', port = $port, launch.browser = FALSE)") >"$log" 2>&1 &
    E2E_PID=$!
    trap '[ -n "$E2E_PID" ] && kill "$E2E_PID" 2>/dev/null || true' EXIT
    wait_for "$url" 90 || { cat "$log" >&2; die "Studio did not start on $url"; }
  fi
  echo "Browser test against $url; screenshots -> ${out#"$REPO"/}"
  (cd "$REPO" && node studio/tests/e2e/linked_workflow.js "$url" "$out")
  if [ -n "$E2E_PID" ]; then
    kill "$E2E_PID" 2>/dev/null || true; wait "$E2E_PID" 2>/dev/null || true; E2E_PID=""
    local n; n="$(grep -c '^Warning' "$log" || true)"
    echo "Server warnings during the run: $n (log: ${log#"$REPO"/})"
    [ "$n" = 0 ] || grep -A2 '^Warning' "$log"
  fi
}

cmd_doctor() {
  echo "platform:   $(platform)"
  echo "lock:       studio/environment/conda-$(platform).lock.txt"
  echo "solver:     $(solver || echo 'none found')"
  local env; env="$(find_env)"
  echo "R env:      ${env:-not found (run studio/dev.sh setup)}"
  if [ -n "$env" ] && [ -x "$env/bin/Rscript" ]; then
    use_env
    Rscript -e 'cat("R:         ", R.version.string, "\n"); for (p in c("shiny","bslib","ggplot2","ggiraph","plotly","DT","testthat")) cat(sprintf("  %-9s %s\n", p, as.character(utils::packageVersion(p))))'
  fi
  echo "node:       $(command -v node >/dev/null 2>&1 && node --version || echo 'not found')"
  if [ -f "$STUDIO/node_modules/playwright/package.json" ]; then
    echo "playwright: $(node -p "require('$STUDIO/node_modules/playwright/package.json').version")"
  else
    echo "playwright: not installed (run studio/dev.sh setup)"
  fi
}

case "${1:-}" in
  setup) shift; cmd_setup "$@" ;;
  start) shift; cmd_start "$@" ;;
  test) shift; cmd_test "$@" ;;
  e2e) shift; cmd_e2e "$@" ;;
  check) shift; cmd_test && cmd_e2e "$@" ;;
  doctor) shift; cmd_doctor ;;
  *) sed -n '2,15p' "$0" | sed 's/^# \{0,1\}//'; [ -z "${1:-}" ] || exit 2 ;;
esac
