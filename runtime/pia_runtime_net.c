#define _POSIX_C_SOURCE 200809L

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <netdb.h>
#include <pthread.h>
#include <stdio.h>
#include <sys/time.h>
#include <unistd.h>
#include <poll.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <time.h>

/* TCP/UDP socket primitives, the registered-fd table, and
   readiness polling behind std_net (split from pia_runtime.c). */

/* TCP primitives behind `std_net`. Descriptors are plain ints at this
   layer; the runtime tracks the sockets it opened so a stale or forged
   descriptor is an `Err`, not an operation on an unrelated descriptor
   the process may have opened since. Expected network failures are
   `Err(strerror)`, never process aborts. */
#define PIA_NET_MAX_FDS 1024
#define PIA_NET_CONNECT_TIMEOUT_MS 10000
#define PIA_NET_IO_TIMEOUT_SECONDS 30

static int pia_net_fds[PIA_NET_MAX_FDS];
static size_t pia_net_fd_count = 0;
/* Sockets may be opened, used, and closed from spawned threads while the
   main thread does the same; unsynchronized updates to the table would
   lose registrations and later report live sockets as invalid. */
static pthread_mutex_t pia_net_lock = PTHREAD_MUTEX_INITIALIZER;

static int pia_net_contains(int fd) {
    int found = 0;
    size_t index = 0;
    pthread_mutex_lock(&pia_net_lock);
    for (index = 0; index < pia_net_fd_count; index++) {
        if (pia_net_fds[index] == fd) found = 1;
    }
    pthread_mutex_unlock(&pia_net_lock);
    return found;
}

static int pia_net_register(int fd) {
    int registered = 0;
    pthread_mutex_lock(&pia_net_lock);
    if (pia_net_fd_count < PIA_NET_MAX_FDS) {
        pia_net_fds[pia_net_fd_count] = fd;
        pia_net_fd_count++;
        registered = 1;
    }
    pthread_mutex_unlock(&pia_net_lock);
    return registered;
}

/* Remove and close while holding the table lock: a concurrent
   connect/accept cannot reuse the fd number between unregister
   and close and then have the closer kill the new socket. */
int pia_net_unregister_and_close(int fd) {
    size_t index = 0;
    int result = 0;
    int saved_errno = 0;
    pthread_mutex_lock(&pia_net_lock);
    for (index = 0; index < pia_net_fd_count; index++) {
        if (pia_net_fds[index] == fd) {
            pia_net_fds[index] = pia_net_fds[pia_net_fd_count - 1];
            pia_net_fd_count--;
            break;
        }
    }
    result = close(fd);
    saved_errno = errno;
    pthread_mutex_unlock(&pia_net_lock);
    errno = saved_errno;
    return result;
}

PValue pia_invalid_socket(void) { return pia_err_value(pia_str("invalid socket")); }

static void pia_net_set_timeouts(int fd) {
    struct timeval timeout;
    timeout.tv_sec = PIA_NET_IO_TIMEOUT_SECONDS;
    timeout.tv_usec = 0;
    (void)setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout));
    (void)setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout));
}

static int pia_net_fd_of(PValue value, const char *operation) {
    if (value.tag != P_INT) pia_fail2(operation, "requires int socket");
    if (value.int_value < 0 || value.int_value > INT_MAX) pia_fail2(operation, "socket fd out of range");
    return (int)value.int_value;
}

int pia_net_port_of(PValue value, const char *operation, int allow_zero) {
    if (value.tag != P_INT) pia_fail2(operation, "requires int port");
    if (value.int_value < (allow_zero ? 0 : 1) || value.int_value > 65535) return -1;
    return (int)value.int_value;
}

static int pia_sockaddr_set_port(struct sockaddr *address, int port) {
    if (address->sa_family == AF_INET) {
        struct sockaddr_in *ipv4 = (struct sockaddr_in *)address;
        ipv4->sin_port = htons((unsigned short)port);
        return 1;
    }
    if (address->sa_family == AF_INET6) {
        struct sockaddr_in6 *ipv6 = (struct sockaddr_in6 *)address;
        ipv6->sin6_port = htons((unsigned short)port);
        return 1;
    }
    return 0;
}

static long long pia_net_now_ms(void) {
    struct timespec now;
    (void)clock_gettime(CLOCK_MONOTONIC, &now);
    return (long long)now.tv_sec * 1000 + now.tv_nsec / 1000000;
}

/* Connect with a bounded wait: a blocking connect to a filtered host
   would otherwise hang for the kernel's SYN retransmit budget. */
static int pia_net_connect_wait(int fd, struct sockaddr *address, socklen_t address_len) {
    int flags = fcntl(fd, F_GETFL, 0);
    if (flags < 0) return errno;
    if (fcntl(fd, F_SETFL, flags | O_NONBLOCK) < 0) return errno;
    if (connect(fd, address, address_len) == 0) {
        if (fcntl(fd, F_SETFL, flags & ~O_NONBLOCK) < 0) return errno;
        return 0;
    }
    if (errno != EINPROGRESS) return errno;
    {
        /* Deadline-based wait: EINTR retries must not restart the
           full timeout (repeated preemption signals would otherwise
           extend the connect without bound). */
        struct pollfd waiting;
        int polled = 0;
        long long deadline = pia_net_now_ms() + PIA_NET_CONNECT_TIMEOUT_MS;
        waiting.fd = fd;
        waiting.events = POLLOUT;
        waiting.revents = 0;
        for (;;) {
            long long remaining = deadline - pia_net_now_ms();
            if (remaining <= 0) return ETIMEDOUT;
            polled = poll(&waiting, 1, (int)remaining);
            if (polled < 0 && errno == EINTR) {
                pia_task_check_cancel();
                continue;
            }
            break;
        }
        if (polled == 0) return ETIMEDOUT;
        if (polled < 0) return errno;
    }
    {
        int socket_error = 0;
        socklen_t error_len = sizeof(socket_error);
        if (getsockopt(fd, SOL_SOCKET, SO_ERROR, &socket_error, &error_len) < 0) return errno;
        if (socket_error != 0) return socket_error;
    }
    if (fcntl(fd, F_SETFL, flags & ~O_NONBLOCK) < 0) return errno;
    return 0;
}

/* Is this resolved address a public (globally routable) endpoint?
   Used by the trusted-URL connect path: validating the hostname
   string lexically is not enough, because DNS can resolve an
   allowlisted name to a loopback/private address (rebinding). The
   check runs on the sockaddr actually connected to, so the validated
   address and the connected address are the same by construction. */
static int pia_sockaddr_is_public(struct sockaddr *address) {
    if (address->sa_family == AF_INET) {
        struct sockaddr_in *in4 = (struct sockaddr_in *)address;
        uint32_t ip = ntohl(in4->sin_addr.s_addr);
        uint32_t a = (ip >> 24) & 0xffu;
        uint32_t b = (ip >> 16) & 0xffu;
        if (a == 0 || a == 10 || a == 127) return 0;
        if (a == 100 && b >= 64 && b <= 127) return 0;
        if (a == 169 && b == 254) return 0;
        if (a == 172 && b >= 16 && b <= 31) return 0;
        if (a == 192 && b == 168) return 0;
        if (a == 192 && b == 0 && ((ip >> 8) & 0xffu) == 2) return 0;
        if (a == 198 && (b == 18 || b == 19)) return 0;
        if (a == 198 && b == 51 && ((ip >> 8) & 0xffu) == 100) return 0;
        if (a == 203 && b == 0 && ((ip >> 8) & 0xffu) == 113) return 0;
        if (a >= 224) return 0;
        return 1;
    }
    if (address->sa_family == AF_INET6) {
        struct sockaddr_in6 *in6 = (struct sockaddr_in6 *)address;
        const unsigned char *bytes = in6->sin6_addr.s6_addr;
        int index = 0;
        int all_zero = 1;
        for (index = 0; index < 16; index++) {
            if (bytes[index] != 0) all_zero = 0;
        }
        if (all_zero) return 0;
        if (bytes[15] == 1) {
            int prefix_zero = 1;
            for (index = 0; index < 15; index++) {
                if (bytes[index] != 0) prefix_zero = 0;
            }
            if (prefix_zero) return 0;
        }
        if (bytes[0] == 0xfe && (bytes[1] & 0xc0) == 0x80) return 0;
        if ((bytes[0] & 0xfe) == 0xfc) return 0;
        if (bytes[0] == 0xff) return 0;
        if (bytes[0] == 0x20 && bytes[1] == 0x01 && bytes[2] == 0x0d && bytes[3] == 0xb8) return 0;
        if (bytes[10] == 0xff && bytes[11] == 0xff) {
            int prefix_zero = 1;
            struct sockaddr_in mapped;
            for (index = 0; index < 10; index++) {
                if (bytes[index] != 0) prefix_zero = 0;
            }
            if (prefix_zero) {
                memset(&mapped, 0, sizeof(mapped));
                mapped.sin_family = AF_INET;
                memcpy(&mapped.sin_addr, bytes + 12, 4);
                return pia_sockaddr_is_public((struct sockaddr *)&mapped);
            }
        }
        return 1;
    }
    return 0;
}

static PValue pia_tcp_connect_impl(PValue host, PValue port_value, int enforce_grant, int block_private) {
    int port = pia_net_port_of(port_value, "tcp_connect", 0);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    int attempted = 0;
    int blocked = 0;
    pia_require_cstr(host, "tcp_connect");
    if (enforce_grant) pia_require_grant("net.connect", host);
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    if (getaddrinfo(host.data, NULL, &hints, &addresses) != 0) { return pia_err_value(pia_str("cannot resolve host")); }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int fd = 0;
        if (block_private && !pia_sockaddr_is_public(current->ai_addr)) {
            blocked = 1;
            continue;
        }
        attempted = 1;
        fd = socket(current->ai_family, current->ai_socktype, current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        if (!pia_sockaddr_set_port(current->ai_addr, port)) {
            last_error = EAFNOSUPPORT;
            (void)close(fd);
            continue;
        }
        last_error = pia_net_connect_wait(fd, current->ai_addr, current->ai_addrlen);
        if (last_error == 0) {
            pia_net_set_timeouts(fd);
            if (!pia_net_register(fd)) {
                (void)close(fd);
                freeaddrinfo(addresses);
                return pia_err_value(pia_str("too many open sockets"));
            }
            freeaddrinfo(addresses);
            return pia_ok_value(pia_int(fd));
        }
        (void)close(fd);
    }
    freeaddrinfo(addresses);
    if (block_private && !attempted && blocked) { return pia_err_value(pia_str("host is not allowed")); }
    return pia_errno_error(last_error);
}

PValue pia_tcp_connect_inner(PValue host, PValue port_value, int enforce_grant) {
    return pia_tcp_connect_impl(host, port_value, enforce_grant, 0);
}

/* Trusted-connect entry point: same grants/timeouts as tcp_connect,
   but every resolved candidate must be a public address — hosts
   resolving to loopback/private/link-local/documentation ranges are
   refused, closing the DNS-rebinding gap in trust_url allowlists. */
PValue pia_tcp_connect_public(PValue host, PValue port_value) {
    return pia_tcp_connect_impl(host, port_value, 1, 1);
}

PValue pia_tcp_connect(PValue host, PValue port_value) { return pia_tcp_connect_inner(host, port_value, 1); }

PValue pia_tcp_listen_inner(PValue host, PValue port_value, int enforce_grant) {
    if (enforce_grant) pia_require_grant("net.listen", host);
    int port = pia_net_port_of(port_value, "tcp_listen", 1);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    pia_require_cstr(host, "tcp_listen");
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    hints.ai_flags = AI_PASSIVE;
    {
        char service[16];
        snprintf(service, sizeof(service), "%d", port);
        if (getaddrinfo(host.len == 0 ? NULL : host.data, service, &hints, &addresses) != 0) {
            return pia_err_value(pia_str("cannot resolve host"));
        }
    }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int enabled = 1;
        int fd = socket(current->ai_family, current->ai_socktype, current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        (void)setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &enabled, sizeof(enabled));
        if (!pia_sockaddr_set_port(current->ai_addr, port)) {
            last_error = EAFNOSUPPORT;
            (void)close(fd);
            continue;
        }
        if (bind(fd, current->ai_addr, current->ai_addrlen) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        if (listen(fd, 16) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        pia_net_set_timeouts(fd);
        if (!pia_net_register(fd)) {
            (void)close(fd);
            freeaddrinfo(addresses);
            return pia_err_value(pia_str("too many open sockets"));
        }
        freeaddrinfo(addresses);
        return pia_ok_value(pia_int(fd));
    }
    freeaddrinfo(addresses);
    return pia_errno_error(last_error);
}

PValue pia_tcp_listen(PValue host, PValue port_value) { return pia_tcp_listen_inner(host, port_value, 1); }

PValue pia_tcp_accept(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_accept");
    int accepted = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    do { accepted = accept(fd, NULL, NULL); } while (accepted < 0 && errno == EINTR);
    if (accepted < 0) return pia_errno_error(errno);
    pia_net_set_timeouts(accepted);
    if (!pia_net_register(accepted)) {
        (void)close(accepted);
        return pia_err_value(pia_str("too many open sockets"));
    }
    return pia_ok_value(pia_int(accepted));
}

PValue pia_tcp_send(PValue fd_value, PValue data) {
    int fd = pia_net_fd_of(fd_value, "tcp_send");
    size_t sent = 0;
#ifdef MSG_NOSIGNAL
    const int flags = MSG_NOSIGNAL;
#else
    const int flags = 0;
#endif
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (data.tag != P_STR) pia_fail("tcp_send requires str data");
    if (data.len == 0) return pia_ok_value(pia_int(0));
    do {
        ssize_t count = send(fd, data.data + sent, data.len - sent, flags);
        if (count < 0) {
            if (errno == EINTR) continue;
            if (sent > 0) return pia_ok_value(pia_int((long long)sent));
            return pia_errno_error(errno);
        }
        if (count == 0) break;
        sent += (size_t)count;
    } while (sent < data.len);
    return pia_ok_value(pia_int((long long)sent));
}

PValue pia_tcp_recv(PValue fd_value, PValue max_bytes_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_recv");
    char buffer[65536];
    size_t requested = 0;
    ssize_t count = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (max_bytes_value.tag != P_INT) pia_fail("tcp_recv requires int size");
    if (max_bytes_value.int_value <= 0) { return pia_err_value(pia_str("invalid recv size")); }
    requested = (size_t)max_bytes_value.int_value;
    if (requested > sizeof(buffer)) requested = sizeof(buffer);
    do { count = recv(fd, buffer, requested, 0); } while (count < 0 && errno == EINTR);
    if (count < 0) return pia_errno_error(errno);
    if (count == 0) return pia_ok_value(pia_str_len("", 0));
    return pia_ok_value(pia_str_len(buffer, (size_t)count));
}

PValue pia_tcp_close(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_close");
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (pia_net_unregister_and_close(fd) < 0) return pia_errno_error(errno);
    return pia_ok_value(pia_unit());
}

PValue pia_udp_bind(PValue port_value) {
    pia_require_grant("net.udp", pia_str(""));
    int port = pia_net_port_of(port_value, "udp_bind", 1);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    int last_error = EINVAL;
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    hints.ai_flags = AI_PASSIVE;
    {
        char service[16];
        snprintf(service, sizeof(service), "%d", port);
        if (getaddrinfo(NULL, service, &hints, &addresses) != 0) {
            return pia_err_value(pia_str("cannot resolve host"));
        }
    }
    for (current = addresses; current != NULL; current = current->ai_next) {
        int fd = socket(current->ai_family, current->ai_socktype, current->ai_protocol);
        if (fd < 0) {
            last_error = errno;
            continue;
        }
        if (bind(fd, current->ai_addr, current->ai_addrlen) < 0) {
            last_error = errno;
            (void)close(fd);
            continue;
        }
        pia_net_set_timeouts(fd);
        if (!pia_net_register(fd)) {
            (void)close(fd);
            freeaddrinfo(addresses);
            return pia_err_value(pia_str("too many open sockets"));
        }
        freeaddrinfo(addresses);
        return pia_ok_value(pia_int(fd));
    }
    freeaddrinfo(addresses);
    return pia_errno_error(last_error);
}

PValue pia_udp_send_to(PValue fd_value, PValue host, PValue port_value, PValue data) {
    pia_require_grant("net.udp", host);
    int fd = pia_net_fd_of(fd_value, "udp_send_to");
    int port = pia_net_port_of(port_value, "udp_send_to", 0);
    struct addrinfo hints;
    struct addrinfo *addresses = NULL;
    struct addrinfo *current = NULL;
    ssize_t sent = -1;
    int last_error = EINVAL;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (port < 0) return pia_err_value(pia_str("invalid port"));
    if (data.tag != P_STR) pia_fail("udp_send_to requires str data");
    pia_require_cstr(host, "udp_send_to");
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_DGRAM;
    if (getaddrinfo(host.data, NULL, &hints, &addresses) != 0) { return pia_err_value(pia_str("cannot resolve host")); }
    for (current = addresses; current != NULL && sent < 0; current = current->ai_next) {
        if (!pia_sockaddr_set_port(current->ai_addr, port)) continue;
        do {
            sent = sendto(fd, data.data, data.len, 0, current->ai_addr, current->ai_addrlen);
        } while (sent < 0 && errno == EINTR);
        if (sent < 0) last_error = errno;
    }
    freeaddrinfo(addresses);
    if (sent < 0) return pia_errno_error(last_error);
    return pia_ok_value(pia_int((long long)sent));
}

PValue pia_udp_recv_from(PValue fd_value, PValue max_bytes_value) {
    int fd = pia_net_fd_of(fd_value, "udp_recv_from");
    char buffer[65536];
    struct sockaddr_storage sender;
    socklen_t sender_len = sizeof(sender);
    size_t requested = 0;
    ssize_t count = 0;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (max_bytes_value.tag != P_INT) pia_fail("udp_recv_from requires int size");
    if (max_bytes_value.int_value <= 0) { return pia_err_value(pia_str("invalid recv size")); }
    requested = (size_t)max_bytes_value.int_value;
    if (requested > sizeof(buffer)) requested = sizeof(buffer);
    do {
        count = recvfrom(fd, buffer, requested, 0, (struct sockaddr *)&sender, &sender_len);
    } while (count < 0 && errno == EINTR);
    if (count < 0) return pia_errno_error(errno);
    {
        char host[128];
        host[0] = '\0';
        long long port = 0;
        if (sender.ss_family == AF_INET) {
            struct sockaddr_in *address = (struct sockaddr_in *)&sender;
            (void)inet_ntop(AF_INET, &address->sin_addr, host, sizeof(host));
            port = ntohs(address->sin_port);
        } else if (sender.ss_family == AF_INET6) {
            struct sockaddr_in6 *address = (struct sockaddr_in6 *)&sender;
            (void)inet_ntop(AF_INET6, &address->sin6_addr, host, sizeof(host));
            port = ntohs(address->sin6_port);
        }
        PValue items[3];
        items[0] = pia_str_len(buffer, (size_t)count);
        items[1] = pia_str(host);
        items[2] = pia_int(port);
        return pia_ok_value(pia_tuple(3, items));
    }
}

PValue pia_set_sock_timeout(PValue fd_value, PValue ms_value) {
    int fd = pia_net_fd_of(fd_value, "set_timeout");
    struct timeval timeout;
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (ms_value.tag != P_INT) pia_fail("set_timeout requires int milliseconds");
    if (ms_value.int_value < 0) { return pia_err_value(pia_str("invalid timeout")); }
    timeout.tv_sec = (time_t)(ms_value.int_value / 1000);
    timeout.tv_usec = (suseconds_t)((ms_value.int_value % 1000) * 1000);
    if (setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout)) < 0 ||
        setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout)) < 0) {
        return pia_errno_error(errno);
    }
    return pia_ok_value(pia_unit());
}

/* Readiness poll over registered socket fds: returns the subset
   readable (or at EOF/error) within timeout_ms (0 = immediate,
   negative waits forever per poll(2) convention — we require
   >= 0 to keep Pia-level loops explicit). EINTR wakes into a
   cancellation check, like pia_sleep_ms. */
PValue pia_poll_readable(PValue fds_value, PValue timeout_value) {
    struct pollfd *pollfds = NULL;
    int count = 0;
    int ready = 0;
    PValue *ready_items = NULL;
    size_t ready_count = 0;
    if (fds_value.tag != P_LIST) pia_fail("poll_readable requires list[int] fds");
    if (timeout_value.tag != P_INT) pia_fail("poll_readable requires int timeout");
    if (timeout_value.int_value < 0 || timeout_value.int_value > INT_MAX) {
        return pia_err_value(pia_str("invalid timeout"));
    }
    count = (int)fds_value.item_count;
    if (count == 0) return pia_ok_value(pia_list(0, NULL));
    pollfds = (struct pollfd *)pia_xmalloc(pia_checked_size_mul(sizeof(struct pollfd), (size_t)count));
    for (int index = 0; index < count; index++) {
        PValue fd_value = fds_value.items[index];
        int fd = pia_net_fd_of(fd_value, "poll_readable");
        if (!pia_net_contains(fd)) {
            pia_gc_free(pollfds);
            return pia_invalid_socket();
        }
        pollfds[index].fd = fd;
        pollfds[index].events = POLLIN;
        pollfds[index].revents = 0;
    }
    {
        /* Deadline-based: EINTR retries share one timeout budget. */
        long long deadline = pia_net_now_ms() + timeout_value.int_value;
        for (;;) {
            long long remaining = deadline - pia_net_now_ms();
            if (remaining < 0) remaining = 0;
            ready = poll(pollfds, (nfds_t)count, (int)remaining);
            if (ready < 0 && errno == EINTR) {
                pia_task_check_cancel();
                continue;
            }
            break;
        }
    }
    if (ready < 0) {
        PValue error = pia_errno_error(errno);
        pia_gc_free(pollfds);
        return error;
    }
    if (ready > 0) {
        ready_items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), (size_t)count));
        for (int index = 0; index < count; index++) {
            if (pollfds[index].revents != 0) { ready_items[ready_count++] = pia_int((long long)pollfds[index].fd); }
        }
        pia_gc_write_barrier(ready_items, pia_checked_size_mul(sizeof(PValue), ready_count));
    }
    pia_gc_free(pollfds);
    if (ready_items == NULL) ready_items = (PValue *)pia_xmalloc(sizeof(PValue));
    {
        PValue result = pia_list(ready_count, ready_items);
        pia_gc_free(ready_items);
        return pia_ok_value(result);
    }
}

/* Single-socket readiness for generated select loops: poll one
   fd with the given timeout (0 = immediate check; the select
   loop uses a short blocking poll when no default case exists).
   The socket value is the opaque std_net.Socket handle, whose
   runtime representation is the raw int fd (the record fallback
   keeps values minted by older contracts readable). */
int pia_socket_readable(PValue socket_value, int timeout_ms) {
    PValue fd_value = socket_value.tag == P_INT ? socket_value : pia_field(socket_value, "fd");
    struct pollfd pollfd;
    int ready = 0;
    if (fd_value.tag != P_INT) pia_fail("readable requires a Socket");
    pollfd.fd = pia_net_fd_of(fd_value, "readable");
    if (!pia_net_contains(pollfd.fd)) return 0;
    pollfd.events = POLLIN;
    pollfd.revents = 0;
    for (;;) {
        ready = poll(&pollfd, 1, timeout_ms);
        if (ready < 0 && errno == EINTR) {
            pia_task_check_cancel();
            continue;
        }
        break;
    }
    /* POLLNVAL (closed fd) is not readability: reporting it ready
       would make generated select loops spin on a dead socket. */
    return ready > 0 && pollfd.revents != 0 && (pollfd.revents & POLLNVAL) == 0;
}

PValue pia_tcp_local_port(PValue fd_value) {
    int fd = pia_net_fd_of(fd_value, "tcp_local_port");
    struct sockaddr_storage address;
    socklen_t address_len = sizeof(address);
    if (!pia_net_contains(fd)) return pia_invalid_socket();
    if (getsockname(fd, (struct sockaddr *)&address, &address_len) < 0) { return pia_errno_error(errno); }
    if (address.ss_family == AF_INET) {
        struct sockaddr_in *ipv4 = (struct sockaddr_in *)&address;
        return pia_ok_value(pia_int((long long)ntohs(ipv4->sin_port)));
    }
    if (address.ss_family == AF_INET6) {
        struct sockaddr_in6 *ipv6 = (struct sockaddr_in6 *)&address;
        return pia_ok_value(pia_int((long long)ntohs(ipv6->sin6_port)));
    }
    return pia_err_value(pia_str("unsupported address family"));
}
