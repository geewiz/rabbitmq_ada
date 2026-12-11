/*
 * RabbitMQ Ada bindings - C helper functions
 * Wraps librabbitmq calls that need C-specific types or conventions
 */

#ifdef _WIN32
#include <winsock2.h>
#else
#include <sys/time.h>
#endif

#include <stddef.h>

#ifdef __has_include
#if __has_include(<rabbitmq-c/ssl_socket.h>)
#define RABBITMQ_ADA_NAMESPACED_HEADERS
#endif
#endif

#ifdef RABBITMQ_ADA_NAMESPACED_HEADERS
#include <rabbitmq-c/amqp.h>
#include <rabbitmq-c/ssl_socket.h>
#else
#include <amqp.h>
#include <amqp_ssl_socket.h>
#endif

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

int rabbitmq_ada_set_client_key(amqp_socket_t *socket, const char *cert,
                                const char *key, const char *password)
{
    if (password != NULL) {
#if AMQP_VERSION >= AMQP_VERSION_CODE(0, 11, 0, 0)
        amqp_ssl_socket_set_key_passwd(socket, password);
#else
        return AMQP_STATUS_UNSUPPORTED;
#endif
    }

    return amqp_ssl_socket_set_key(socket, cert, key);
}
