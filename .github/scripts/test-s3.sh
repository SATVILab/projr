#!/usr/bin/env bash
set -euo pipefail

tier=${1:-smoke}
if [[ $# -gt 1 || ! $tier =~ ^(smoke|standard|comprehensive)$ ]]; then
  echo "Usage: bash .github/scripts/test-s3.sh [smoke|standard|comprehensive]" >&2
  exit 2
fi

cd "$(dirname "$0")/../.."
Rscript --vanilla -e 'if (!requireNamespace("paws.storage", quietly = TRUE)) stop("Install paws.storage to run the S3 fixture.", call. = FALSE)'

container=$(docker run --detach --rm --publish 127.0.0.1::9000 \
  --tmpfs /data:rw,uid=10001,gid=10001 \
  -e RUSTFS_ACCESS_KEY=projrsmoke -e RUSTFS_SECRET_KEY=projrsmoke-secret \
  -e RUSTFS_REGION=us-east-1 -e RUSTFS_CHECK_UPDATE=false \
  rustfs/rustfs@sha256:69bd3c4d8d79b74723bfd68c9fbd9085155d4d4b44a5a136d87502f3075cc68c)
trap 'docker rm -f "$container" >/dev/null 2>&1 || true' EXIT

address=$(docker port "$container" 9000/tcp)
if [[ ! $address =~ ^127\.0\.0\.1:[0-9]+$ ]]; then
  echo "Could not find the disposable S3 server's loopback port." >&2
  exit 1
fi
export PROJR_SMOKE_S3_ENDPOINT="http://$address"
export PROJR_SMOKE_S3_BUCKET=projr-smoke
export NO_PROXY=127.0.0.1 no_proxy=127.0.0.1

curl --fail --silent --show-error --retry 10 --retry-delay 1 \
  --retry-connrefused --max-time 5 "$PROJR_SMOKE_S3_ENDPOINT/health/ready" >/dev/null

Rscript --vanilla - <<'RSCRIPT'
client <- paws.storage::s3(config = list(
  region = "us-east-1",
  endpoint = Sys.getenv("PROJR_SMOKE_S3_ENDPOINT"),
  s3_force_path_style = TRUE,
  credentials = list(creds = list(
    access_key_id = "projrsmoke",
    secret_access_key = "projrsmoke-secret"
  ))
))
invisible(client$create_bucket(Bucket = Sys.getenv("PROJR_SMOKE_S3_BUCKET")))
RSCRIPT

Rscript --vanilla .github/scripts/smoke-remotes.R s3 "$tier"
