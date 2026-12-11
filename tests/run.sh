#!/usr/bin/env bash
set -euo pipefail

CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."

printf 'Build and link test mains\n'
alr -n build --stop-after=generation
alr -n exec -- gprbuild -P tests/tests.gpr

printf 'Run broker-free tests\n'
./bin/test_client_urls
./bin/rabbitmq-client-test_confirmation_wait

metadata=$(alr --format=toml -n show --external-detect librabbitmq)
version_line=$(sed -n '/^[[:blank:]]*version[[:blank:]]*=/p' <<< "$metadata")
number='(0|[1-9][0-9]*)'
version_pattern="^[[:blank:]]*version[[:blank:]]*=[[:blank:]]*\"($number\.$number\.$number)\"[[:blank:]]*$"
if [[ ! $version_line =~ $version_pattern ]]; then
  printf 'Missing or malformed librabbitmq version in Alire detection output\n' >&2
  exit 1
fi

version=${BASH_REMATCH[1]}
major=${BASH_REMATCH[2]}
minor=${BASH_REMATCH[3]}
if (( major != 0 || minor >= 11 )); then
  printf 'Skip TLS diagnostic: librabbitmq %s supports TLS key passwords\n' "$version"
  exit 0
fi

printf 'Check unsupported TLS key password diagnostic (librabbitmq %s)\n' "$version"
alr -n exec -- gprbuild -P tests/tests.gpr test_unsupported_tls_key_password.adb

fixture_dir=$(mktemp -d)
trap 'rm -rf -- "$fixture_dir"' EXIT

if ! openssl req -x509 -newkey rsa:2048 -sha256 -days 1 \
  -subj '/CN=localhost' -passout pass:issue-11-fixture \
  -out "$fixture_dir/cert.pem" -keyout "$fixture_dir/key.pem" \
  >"$fixture_dir/openssl.log" 2>&1; then
  cat "$fixture_dir/openssl.log" >&2
  exit 1
fi

./bin/test_unsupported_tls_key_password "$fixture_dir/cert.pem" "$fixture_dir/key.pem"
