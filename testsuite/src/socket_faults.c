// SPDX-FileCopyrightText: 2026 Max Reznik <reznikmm@gmail.com>
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

#define _GNU_SOURCE
#include <sys/socket.h>
#include <sys/epoll.h>
#include <errno.h>

// One-shot faults are local to the serial test runner thread.
static _Thread_local int fault;
static _Thread_local int watched = -1;
static _Thread_local int closes;

int __real_close(int);
int __wrap_close(int descriptor) {
    if (watched >= 0 && descriptor == watched)
        ++closes;
    return __real_close(descriptor);
}

int close_count(void) {
    watched = -1;
    return closes;
}

void fail_next(int operation) {
    fault = operation;
}

static int fail(int operation) {
    if (fault != operation)
        return 0;
    fault = 0;
    errno = EMFILE;
    return 1;
}

int __real_socket(int, int, int);
int __wrap_socket(int domain, int type, int protocol) {
    return fail(1) ? -1 : __real_socket(domain, type, protocol);
}

int __real_listen(int, int);
int __wrap_listen(int socket, int backlog) {
    return fail(2) ? -1 : __real_listen(socket, backlog);
}

int __real_epoll_ctl(int, int, int, struct epoll_event *);
int __wrap_epoll_ctl(int poll, int operation, int socket,
                     struct epoll_event *event) {
    if (operation == EPOLL_CTL_ADD && fail(6)) {
        watched = socket;
        closes = 0;
        return __real_epoll_ctl(-1, operation, socket, event);
    }
    if (operation == EPOLL_CTL_ADD && fail(3))
        return -1;
    return __real_epoll_ctl(poll, operation, socket, event);
}

int __real_accept4(int, struct sockaddr *, socklen_t *, int);
int __wrap_accept4(int socket, struct sockaddr *address,
                   socklen_t *length, int flags) {
    if (fail(5))
        return __real_accept4(-1, address, length, flags);
    return fail(4) ? -1 : __real_accept4(socket, address, length, flags);
}
