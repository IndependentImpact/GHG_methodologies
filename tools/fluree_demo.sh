#!/usr/bin/env bash
# Start or stop a throwaway local Fluree server for the Fluree demo vignette
# and the integration tests. The server keeps its data inside the container,
# so `stop` discards everything. It listens on the loopback interface only
# and has no authentication: never use it for real data.

set -euo pipefail

NAME="ghg-fluree-demo"
PORT="${CDM_FLUREE_PORT:-8095}"
IMAGE="fluree/server:4.2.1"

command -v docker >/dev/null || { echo "ERROR: docker is not installed" >&2; exit 1; }

case "${1:-}" in
  start)
    if ! docker ps --format '{{.Names}}' | grep -qx "$NAME"; then
      docker run -d --rm --name "$NAME" -p "127.0.0.1:${PORT}:8090" "$IMAGE" >/dev/null
    fi
    for _ in $(seq 1 30); do
      if curl -sf "http://127.0.0.1:${PORT}/health" >/dev/null; then
        echo "export CDM_FLUREE_URL=http://127.0.0.1:${PORT}"
        exit 0
      fi
      sleep 1
    done
    echo "ERROR: Fluree did not become healthy on port ${PORT}; see: docker logs ${NAME}" >&2
    exit 1
    ;;
  stop)
    if docker ps --format '{{.Names}}' | grep -qx "$NAME"; then
      docker stop "$NAME" >/dev/null
    fi
    ;;
  *)
    echo "usage: $0 start|stop" >&2
    exit 2
    ;;
esac
