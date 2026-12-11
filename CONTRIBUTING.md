# Contributing

Contributions are welcome. When opening a pull request:

- Explain what changed and how you verified it.
- Update the README if the change affects installation, supported platforms, features, or usage.
- Do not change the version number in `alire.toml` or edit `CHANGELOG.md`. The maintainer updates both when preparing a new release.

## Running tests

Install Alire and the [librabbitmq development package](README.md#requirements),
then run `tests/run.sh` from the checkout. CI uses the same command.

The command links the test executables and runs the broker-free suite. With
librabbitmq older than 0.11, install OpenSSL for the TLS key password regression
test.
