# RabbitMQ Ada

Ada bindings for the [librabbitmq](https://github.com/alanxz/rabbitmq-c) C client library.

## Overview

This library provides Ada bindings for RabbitMQ, allowing Ada programs to communicate with RabbitMQ message brokers using the AMQP 0-9-1 protocol.

The library is structured in two layers:

- **Thin binding** (`RabbitMQ.C_Binding`): Low-level 1:1 mapping to the C API (private)
- **Thick binding** (`RabbitMQ.Connections`, etc.): Ada-idiomatic API with tagged types, exceptions, and automatic resource management
- A **Client package** that provides a simple, high-level interface to RabbitMQ features.

## Features

- Connection management with RAII (automatic cleanup)
- PLAIN authentication
- Exception-based error handling
- Portable across platforms (no platform-specific dependencies)
- TLS support
- Opt-in publisher confirms

## Requirements

- GNAT Ada compiler (tested with GNAT 16)
- librabbitmq development package
  - Ubuntu/Debian: `sudo apt install librabbitmq-dev`
  - Fedora/CentOS/RHEL: `sudo dnf install librabbitmq-devel`
  - OpenSUSE: `sudo zypper install librabbitmq-devel`

Password-protected TLS client keys require librabbitmq 0.11 or later. Ubuntu
22.04's stock package supports plain AMQP and TLS without a password-protected
client key.

## Installation

Using [Alire](https://alire.ada.dev/):

```bash
alr with rabbitmq
```

Or clone and build manually:

```bash
git clone https://github.com/geewiz/rabbitmq_ada.git
cd rabbitmq-ada
alr build
```
If using `rabbitmq` with [Alire](https://alire.ada.dev/) on Linux, `alr build` will prompt to
install the `librabbitmq` system package if not already installed.  On Windows, `alr with` will
download the `librabbitmq` dependency.

## Usage

See the `examples/` directory for usage examples.

### Consumer prefetch

To limit unacknowledged deliveries for a manual-ack consumer, set prefetch
on the open channel before calling `RabbitMQ.Consuming.Start_Consumer`:

```ada
RabbitMQ.Channels.Set_Prefetch (Ch, Count => 1);
```

Each manual-ack consumer started afterward on that channel gets its own limit.
This does not change existing consumers or affect auto-ack consumers or
`Get_Message`. Pass `0` to request no count limit, subject to broker limits.
On a channel where you never call `Set_Prefetch`, the broker default remains
in effect.

### Publisher confirms

Use `RabbitMQ.Client.Confirmed_Publisher` when you need RabbitMQ to confirm a
publish. It owns a dedicated connection and channel and confirms one message at
a time. Do not call it concurrently from multiple Ada tasks. Use a separate
connection for queues, bindings, and consumers.
Existing `Publish` calls do not wait for confirmation.

This example explicitly declares a durable topic exchange named `orders`.
If the exchange is already provisioned, omit `Declare_Exchange`;
`Publish_Confirmed` never declares exchanges. To route the message to a queue,
bind that queue to `orders` with a binding key that matches `order.created`.

```ada
with Ada.Text_IO;
with RabbitMQ.Client;
with RabbitMQ.Exchanges;
with RabbitMQ.Messages;

procedure Send_Order is
   package Client renames RabbitMQ.Client;
   Publisher : Client.Confirmed_Publisher;
begin
   Client.Connect (Publisher, "amqp://guest:guest@localhost");
   Client.Declare_Exchange
     (Publisher => Publisher,
      Exchange  => "orders",
      Kind      => RabbitMQ.Exchanges.Topic,
      Durable   => True);

   case Client.Publish_Confirmed
     (Publisher   => Publisher,
      Exchange    => "orders",
      Routing_Key => "order.created",
      Message     => RabbitMQ.Messages.Persistent_Message ("order-123"),
      Timeout_Ms  => 5_000)
   is
      when Client.Acknowledged =>
         Ada.Text_IO.Put_Line ("Broker acknowledged the publish");
      when Client.Rejected =>
         Ada.Text_IO.Put_Line ("Broker rejected the publish");
      when Client.Unknown =>
         Ada.Text_IO.Put_Line ("No confirmation; the message may have arrived");
   end case;
end Send_Order;
```

For AMQP without TLS, you can pass `Host`, `Port`, `User`, `Password`, and
`Virtual_Host` directly to `Client.Connect`. Pass credentials and the virtual
host as literal strings, not URL-encoded values. For TLS, use the `amqps://`
URL overload.

`Timeout_Ms` bounds the wait for a confirmation, not the socket write.
`Unknown` closes the publisher. Call `Connect` again before publishing; the
library does not retry, because retrying can duplicate a message that RabbitMQ
already accepted.

If a declaration conflicts with an existing exchange, `Declare_Exchange`
raises `RabbitMQ.Exceptions.Protocol_Error`. Call `Connect` again before
publishing.

The confirmed publisher sends non-mandatory messages. RabbitMQ can acknowledge
a publish even if it routed to no queue. A confirmation does not tell you
whether a consumer processed the message.

### Queue declaration arguments

To let RabbitMQ delete an unused queue after 10 minutes, pass `x-expires` as
an integer in milliseconds. Given an open `RabbitMQ.Client.Connection` named
`C`:

```ada
RabbitMQ.Client.Declare_Queue
  (C         => C,
   Queue     => "work",
   Durable   => True,
   Arguments => (1 => RabbitMQ.Queues.Field ("x-expires", 600_000)));
```

`Field` also accepts UTF-8 strings and Booleans. Use the same flags and
arguments when redeclaring an existing queue after reconnecting.

## Testing

### Prerequisites

- Docker (for running RabbitMQ)
- Ubuntu 24.04 development environment (or compatible)

### Running Tests

1. Start a RabbitMQ instance:

   ```bash
   docker run -d --name rabbitmq-test -p 5672:5672 rabbitmq:3-management
   ```

2. Wait a few seconds for RabbitMQ to start, then build and run the tests:

   ```bash
   alr build
   alr exec -- gprbuild -P tests/tests.gpr
   bin/test_connection
   bin/test_prefetch
   bin/test_queue_arguments
   ```

   To run the publisher-confirm tests against the same broker, first install
   the queue policy that makes RabbitMQ reject publishes once the test queue
   holds one message:

   ```bash
   docker exec rabbitmq-test rabbitmqctl set_policy --apply-to queues \
     gh5-confirm-capacity '^gh5-confirm-capacity-' \
     '{"max-length":1,"overflow":"reject-publish"}'
   bin/test_publisher_ack
   bin/test_publisher_nack
   bin/test_publisher_channel_close
   bin/test_publisher_declare_exchange
   ```

   To test a confirmed publish with a literal `@` in the password, create a
   dedicated user and virtual host on the disposable broker:

   ```bash
   docker exec rabbitmq-test rabbitmqctl add_vhost gh13-confirms
   docker exec rabbitmq-test rabbitmqctl add_user gh13-publisher 'p@ss'
   docker exec rabbitmq-test rabbitmqctl set_permissions -p gh13-confirms \
     gh13-publisher '^$' '^amq\.direct$' '^$'
   bin/test_publisher_connection_fields
   ```

   Set `RABBITMQ_TEST_PORT` if the test broker is not on port 5672.
   The scripted timeout and disconnect test needs no broker:

   ```bash
   bin/rabbitmq-client-test_confirmation_wait
   ```

3. Clean up when done:

   ```bash
   docker stop rabbitmq-test && docker rm rabbitmq-test
   ```

## License

MIT License - see LICENSE file for details.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md) for contribution guidelines.
