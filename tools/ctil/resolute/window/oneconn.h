/* oneconn.h - a raw connection to the window system is one thread's at a time (winxraw.c, winwlraw.c).
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * The thread that shows a picture and the one that pumps may be two: a guest's look at its pad pumps, on the thread
 * that runs the guest. They share the bytes in and out, the next id and what is noted of each buffer. A server's
 * answer that one thread reads while the other has still to note its question is lost, and a buffer that is never
 * let go again is a picture less, three of them a window that stands still.
 *
 * The back end defines its calls as conn_*, and includes this file at its end: here they are the window's own, each
 * with the connection held.
 *   the pump      never waits: where another thread has the connection, that one takes the events
 *   a wait        for the server's answer keeps the connection, since the waiter reads all that comes. A wait for
 *                 something else (a GPU's fence) is the back end's to do in conn_fence, before it is held
 */
#ifndef RESOLUTE_WINDOW_ONECONN_H
#define RESOLUTE_WINDOW_ONECONN_H

#include <pthread.h>

static pthread_mutex_t conn_mutex = PTHREAD_MUTEX_INITIALIZER;

#define CONN_HELD(type, call) do {			\
	type held_result;				\
	pthread_mutex_lock(&conn_mutex);		\
	held_result = call;				\
	pthread_mutex_unlock(&conn_mutex);		\
	return held_result;				\
} while (0)

uint32_t CTIL_N(win_pump)(void)
{
	uint32_t n;
	if (pthread_mutex_trylock(&conn_mutex))
		return 0;
	n = conn_pump();
	pthread_mutex_unlock(&conn_mutex);
	return n;
}

int CTIL_N(win_available)(void) { CONN_HELD(int, conn_available()); }

int CTIL_N(win_open)(uint32_t w, uint32_t width, uint32_t height, uint32_t flags)
{
	CONN_HELD(int, conn_open(w, width, height, flags));
}

void CTIL_N(win_close)(uint32_t w)
{
	pthread_mutex_lock(&conn_mutex);
	conn_close(w);
	pthread_mutex_unlock(&conn_mutex);
}

uint32_t *CTIL_N(win_pic_begin)(uint32_t w, uint32_t width, uint32_t height)
{
	CONN_HELD(uint32_t *, conn_pic_begin(w, width, height));
}

int CTIL_N(win_pic_show)(uint32_t w, uint32_t width, uint32_t height)
{
	CONN_HELD(int, conn_pic_show(w, width, height));
}

int CTIL_N(win_dmabuf_import)(uint32_t w, uint32_t i, int fd, uint32_t width, uint32_t height, uint32_t stride,
			      uint32_t offset, uint32_t fourcc, uint64_t modifier)
{
	CONN_HELD(int, conn_dmabuf_import(w, i, fd, width, height, stride, offset, fourcc, modifier));
}

int CTIL_N(win_dmabuf_show)(uint32_t w, uint32_t i, int acquire_fence_fd)
{
	acquire_fence_fd = conn_fence(acquire_fence_fd);
	CONN_HELD(int, conn_dmabuf_show(w, i, acquire_fence_fd));
}

int CTIL_N(win_dmabuf_idle)(uint32_t w, uint32_t i) { CONN_HELD(int, conn_dmabuf_idle(w, i)); }

#endif /* RESOLUTE_WINDOW_ONECONN_H */
