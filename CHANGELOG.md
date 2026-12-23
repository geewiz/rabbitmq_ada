# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.5.0] - 2026-12-23

### Added

- Allow confirmed publishers to declare exchanges explicitly on their own connection ([#15](https://github.com/geewiz/rabbitmq_ada/issues/15)).

## [0.4.0] - 2026-12-13

### Added

- Accept literal connection fields for confirmed publishers using plain AMQP ([#13](https://github.com/geewiz/rabbitmq_ada/issues/13)).

## [0.3.1] - 2026-12-11

### Fixed

- Fix linking executables that use publisher confirms against Ubuntu 22.04's stock librabbitmq. Report when librabbitmq does not support password-protected TLS client keys ([#11](https://github.com/geewiz/rabbitmq_ada/issues/11)).

## [0.3.0] - 2026-12-10

### Added

- Add `RabbitMQ.Channels.Set_Prefetch` to limit unacknowledged deliveries per manual-ack consumer ([#6](https://github.com/geewiz/rabbitmq_ada/issues/6)).
- Add `RabbitMQ.Client.Confirmed_Publisher` for opt-in publisher confirms that distinguish broker acknowledgements, rejections, and unknown outcomes ([#5](https://github.com/geewiz/rabbitmq_ada/issues/5)).
- Accept typed arguments such as `x-expires` when declaring queues ([#7](https://github.com/geewiz/rabbitmq_ada/issues/7)).

### Changed

- Calls that omit queue arguments still work. Code that depends on the exact `Declare_Queue` subprogram profile must account for the new parameter ([#7](https://github.com/geewiz/rabbitmq_ada/issues/7)).

## [0.2.0] - 2026-09-30

### Added

- Add OpenSUSE, CentOS, and RHEL distribution integration and document installing `librabbitmq-devel` on these platforms ([#3](https://github.com/geewiz/rabbitmq_ada/pull/3)).

### Changed

- Rename the compiled Ada library to `rabbitmq_ada` to avoid a case-insensitive Windows filename collision with the `librabbitmq` dependency ([#3](https://github.com/geewiz/rabbitmq_ada/pull/3)).

## [0.1.1] - 2026-09-25

### Fixed

- Parse AMQP URI virtual hosts without including the path separator, preserve an explicitly empty virtual host, and decode percent-encoded names such as `/%2F` ([#1](https://github.com/geewiz/rabbitmq_ada/issues/1)).

[Unreleased]: https://github.com/geewiz/rabbitmq_ada/compare/v0.5.0...HEAD
[0.5.0]: https://github.com/geewiz/rabbitmq_ada/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/geewiz/rabbitmq_ada/compare/v0.3.1...v0.4.0
[0.3.1]: https://github.com/geewiz/rabbitmq_ada/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/geewiz/rabbitmq_ada/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/geewiz/rabbitmq_ada/compare/v0.1.1...v0.2.0
[0.1.1]: https://github.com/geewiz/rabbitmq_ada/compare/8884fd726f01b797952703a1cfabfad866318d68...3f587173e29138ea1598feb8eac83721474f0d96
