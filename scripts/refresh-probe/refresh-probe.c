// The probe of bin/refresh_stats: reports when each frame reached the screen.
//
// A 1x1 transparent, click-through overlay window that gives the compositor a new picture at
// every refresh and asks when each one was shown (Wayland's presentation-time protocol). So the
// compositor draws a frame at every refresh while this runs, and each refresh without one is a
// skipped refresh.
//
// Usage: probe [efficient]
//
// That costs power on a screen that would otherwise stand still: the compositor and the graphics
// card never idle. With `efficient` this only runs while the machine is in use: it stops giving
// pictures once the compositor says there was no input for IDLE_MS (the idle-notify protocol:
// mouse, keyboard, touch; an app that keeps the screen awake, as a video player does, counts as
// use), and starts again at the next input. A still screen that nobody touches is then left
// alone. The compositor has no way to tell when it draws a frame of its own accord: asking when
// the next frame is shown makes it draw one.
//
// Run by bin/ui/refresh_stats/collector.py, which reads its output:
//
//   F FRAME_TIME MONOTONIC RAW REFRESH_NS   a frame was shown at FRAME_TIME (the vblank's time, as
//                                           the driver gave it). MONOTONIC and RAW are
//                                           CLOCK_MONOTONIC and CLOCK_MONOTONIC_RAW when that
//                                           reached this program, which tells the clock that
//                                           FRAME_TIME is on. REFRESH_NS is the screen's refresh
//                                           period as the compositor states it, 0 if it varies.
//   D MONOTONIC                             a frame was never shown
//   I MONOTONIC                             with `efficient`: the machine is idle and the frames
//                                           stop here, until the next F
//
// Times are in seconds. Built on the machine by scripts/refresh-probe/build.
//
// Author: Danylo Malyuta, 2026.
#define _GNU_SOURCE
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include <wayland-client.h>

#include "ext-idle-notify-v1.h"
#include "presentation-time.h"
#include "wlr-layer-shell-unstable-v1.h"

static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct zwlr_layer_shell_v1 *layer_shell;
static struct wp_presentation *presentation;
static struct wl_surface *surface;
static struct wl_buffer *buffers[2];
static int cur;
static struct wl_seat *seat;
static struct ext_idle_notifier_v1 *idle_notifier;

#define IDLE_MS 1000 // With `efficient`: this long without input, and the frames stop.
static int active = 1;   // Whether frames are wanted now: always, but with `efficient` while idle.
static int waiting;      // Whether a picture was given whose next one hasn't been asked for yet.
static int outstanding;  // The pictures given that weren't heard of yet: shown or not.

static double clock_now(clockid_t id)
{
    struct timespec ts;
    clock_gettime(id, &ts);
    return ts.tv_sec + ts.tv_nsec / 1e9;
}

static void registry_global(void *data, struct wl_registry *reg, uint32_t name, const char *iface, uint32_t version)
{
    if (!strcmp(iface, wl_compositor_interface.name))
        compositor = wl_registry_bind(reg, name, &wl_compositor_interface, 4);
    else if (!strcmp(iface, wl_shm_interface.name))
        shm = wl_registry_bind(reg, name, &wl_shm_interface, 1);
    else if (!strcmp(iface, zwlr_layer_shell_v1_interface.name))
        layer_shell = wl_registry_bind(reg, name, &zwlr_layer_shell_v1_interface, 1);
    else if (!strcmp(iface, wp_presentation_interface.name))
        presentation = wl_registry_bind(reg, name, &wp_presentation_interface, 1);
    else if (!strcmp(iface, wl_seat_interface.name) && !seat)
        seat = wl_registry_bind(reg, name, &wl_seat_interface, 1);
    else if (!strcmp(iface, ext_idle_notifier_v1_interface.name))
        idle_notifier = wl_registry_bind(reg, name, &ext_idle_notifier_v1_interface, 1);
}
static void registry_remove(void *d, struct wl_registry *r, uint32_t n) {}
static const struct wl_registry_listener registry_listener = {registry_global, registry_remove};

// The last picture given before going idle was heard of: the frames stop here.
static void heard(void)
{
    if (--outstanding == 0 && !active)
        printf("I %.6f\n", clock_now(CLOCK_MONOTONIC));
}

static void fb_sync_output(void *d, struct wp_presentation_feedback *f, struct wl_output *o) {}
static void fb_presented(void *d, struct wp_presentation_feedback *f, uint32_t sec_hi, uint32_t sec_lo, uint32_t nsec,
                         uint32_t refresh, uint32_t seq_hi, uint32_t seq_lo, uint32_t flags)
{
    double t = (((uint64_t)sec_hi << 32) | sec_lo) + nsec / 1e9;
    printf("F %.6f %.6f %.6f %u\n", t, clock_now(CLOCK_MONOTONIC), clock_now(CLOCK_MONOTONIC_RAW), refresh);
    wp_presentation_feedback_destroy(f);
    heard();
}
static void fb_discarded(void *d, struct wp_presentation_feedback *f)
{
    printf("D %.6f\n", clock_now(CLOCK_MONOTONIC));
    wp_presentation_feedback_destroy(f);
    heard();
}
static const struct wp_presentation_feedback_listener fb_listener = {fb_sync_output, fb_presented, fb_discarded};

static int configured;
static void draw(void);
static void frame_done(void *d, struct wl_callback *cb, uint32_t time)
{
    wl_callback_destroy(cb);
    waiting = 0;
    if (active)
        draw();
}
static const struct wl_callback_listener frame_listener = {frame_done};

// Give the compositor the other of the two pictures, and ask to hear when it is shown and when
// the next one is wanted.
static void draw(void)
{
    cur ^= 1;
    waiting = 1;
    outstanding++;
    wl_surface_attach(surface, buffers[cur], 0, 0);
    wl_surface_damage_buffer(surface, 0, 0, 1, 1);
    wl_callback_add_listener(wl_surface_frame(surface), &frame_listener, NULL);
    wp_presentation_feedback_add_listener(wp_presentation_feedback(presentation, surface), &fb_listener, NULL);
    wl_surface_commit(surface);
}

// The machine went idle: no more pictures after the one that is out. And is in use again.
static void idle_idled(void *d, struct ext_idle_notification_v1 *n)
{
    active = 0;
}
static void idle_resumed(void *d, struct ext_idle_notification_v1 *n)
{
    active = 1;
    if (configured && !waiting)
        draw();
}
static const struct ext_idle_notification_v1_listener idle_listener = {idle_idled, idle_resumed};

static void ls_configure(void *d, struct zwlr_layer_surface_v1 *ls, uint32_t serial, uint32_t w, uint32_t h)
{
    zwlr_layer_surface_v1_ack_configure(ls, serial);
    if (!configured) {
        configured = 1;
        draw();
    }
}
static void ls_closed(void *d, struct zwlr_layer_surface_v1 *ls) { exit(0); }
static const struct zwlr_layer_surface_v1_listener ls_listener = {ls_configure, ls_closed};

int main(int argc, char **argv)
{
    int efficient = argc > 1 && !strcmp(argv[1], "efficient");
    setvbuf(stdout, NULL, _IOLBF, 0);
    struct wl_display *dpy = wl_display_connect(NULL);
    if (!dpy)
        return fprintf(stderr, "refresh-probe: no Wayland display\n"), 1;
    struct wl_registry *reg = wl_display_get_registry(dpy);
    wl_registry_add_listener(reg, &registry_listener, NULL);
    wl_display_roundtrip(dpy);
    if (!compositor || !shm || !layer_shell || !presentation)
        return fprintf(stderr, "refresh-probe: the compositor lacks layer-shell or presentation-time\n"), 1;
    if (efficient && (!seat || !idle_notifier))
        fprintf(stderr, "refresh-probe: the compositor doesn't tell when the machine is idle: running all the time\n");
    else if (efficient)
        ext_idle_notification_v1_add_listener(
            ext_idle_notifier_v1_get_idle_notification(idle_notifier, IDLE_MS, seat), &idle_listener, NULL);

    // Two pictures of one pixel: fully transparent, and nearly so. A real change at each frame, so
    // the compositor shows each one, and still nothing to see.
    int fd = memfd_create("refresh-probe", MFD_CLOEXEC);
    if (fd < 0 || ftruncate(fd, 8) < 0)
        return perror("refresh-probe"), 1;
    uint32_t *px = mmap(NULL, 8, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    px[0] = 0x00000000;
    px[1] = 0x01000000;
    struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, 8);
    buffers[0] = wl_shm_pool_create_buffer(pool, 0, 1, 1, 4, WL_SHM_FORMAT_ARGB8888);
    buffers[1] = wl_shm_pool_create_buffer(pool, 4, 1, 1, 4, WL_SHM_FORMAT_ARGB8888);

    surface = wl_compositor_create_surface(compositor);
    // Click-through: an empty input region.
    struct wl_region *empty = wl_compositor_create_region(compositor);
    wl_surface_set_input_region(surface, empty);
    wl_region_destroy(empty);
    struct zwlr_layer_surface_v1 *ls = zwlr_layer_shell_v1_get_layer_surface(
        layer_shell, surface, NULL, ZWLR_LAYER_SHELL_V1_LAYER_OVERLAY, "refresh-probe");
    zwlr_layer_surface_v1_set_size(ls, 1, 1);
    zwlr_layer_surface_v1_set_anchor(ls, ZWLR_LAYER_SURFACE_V1_ANCHOR_BOTTOM | ZWLR_LAYER_SURFACE_V1_ANCHOR_RIGHT);
    zwlr_layer_surface_v1_set_exclusive_zone(ls, -1);
    zwlr_layer_surface_v1_set_keyboard_interactivity(ls, 0);
    zwlr_layer_surface_v1_add_listener(ls, &ls_listener, NULL);
    wl_surface_commit(surface);

    while (wl_display_dispatch(dpy) != -1) {
    }
    return 0;
}
