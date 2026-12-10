/*
 * RabbitMQ Ada bindings - C helper functions
 * Wraps librabbitmq calls that need C-specific types or conventions
 */

#ifdef _WIN32
#include <winsock2.h>
#else
#include <sys/time.h>
#endif

#include <amqp.h>
#include <amqp_tcp_socket.h>

/* Wrapper for amqp_login with PLAIN authentication */
amqp_rpc_reply_t rabbitmq_ada_login_plain(
    amqp_connection_state_t state,
    const char *vhost,
    int channel_max,
    int frame_max,
    int heartbeat,
    const char *username,
    const char *password)
{
    return amqp_login(state, vhost, channel_max, frame_max, heartbeat,
                      AMQP_SASL_METHOD_PLAIN, username, password);
}

int rabbitmq_ada_wait_frame(amqp_connection_state_t state,
                            amqp_frame_t *frame, long long timeout_us)
{
    struct timeval timeout = {
        .tv_sec = timeout_us / 1000000,
        .tv_usec = timeout_us % 1000000
    };
    return amqp_simple_wait_frame_noblock(state, frame, &timeout);
}
