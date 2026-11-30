// The probe of bin/refresh_stats: reports when each frame reached the screen.
//
// A 1x1 transparent, click-through overlay window that gives the compositor a new picture at
// every refresh and asks when each one was shown (Wayland's presentation-time protocol). So the
// compositor draws a frame at every refresh while this runs, and each refresh without one is a
// skipped refresh. Run by bin/ui/refresh_stats/collector.py, which reads its output:
//
//   F FRAME_TIME MONOTONIC RAW REFRESH_NS   a frame was shown at FRAME_TIME (the vblank's time, as
//                                           the driver gave it). MONOTONIC and RAW are
//                                           CLOCK_MONOTONIC and CLOCK_MONOTONIC_RAW when that
//                                           reached this program, which tells the clock that
//                                           FRAME_TIME is on. REFRESH_NS is the screen's refresh
//                                           period as the compositor states it, 0 if it varies.
//   D MONOTONIC                             a frame was never shown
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

#include "presentation-time.h"
#include "wlr-layer-shell-unstable-v1.h"

static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct zwlr_layer_shell_v1 *layer_shell;
static struct wp_presentation *presentation;
static struct wl_surface *surface;
static struct wl_buffer *buffers[2];
static int cur;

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
}
static void registry_remove(void *d, struct wl_registry *r, uint32_t n) {}
static const struct wl_registry_listener registry_listener = {registry_global, registry_remove};

static void fb_sync_output(void *d, struct wp_presentation_feedback *f, struct wl_output *o) {}
static void fb_presented(void *d, struct wp_presentation_feedback *f, uint32_t sec_hi, uint32_t sec_lo, uint32_t nsec,
                         uint32_t refresh, uint32_t seq_hi, uint32_t seq_lo, uint32_t flags)
{
    double t = (((uint64_t)sec_hi << 32) | sec_lo) + nsec / 1e9;
    printf("F %.6f %.6f %.6f %u\n", t, clock_now(CLOCK_MONOTONIC), clock_now(CLOCK_MONOTONIC_RAW), refresh);
    wp_presentation_feedback_destroy(f);
}
static void fb_discarded(void *d, struct wp_presentation_feedback *f)
{
    printf("D %.6f\n", clock_now(CLOCK_MONOTONIC));
    wp_presentation_feedback_destroy(f);
}
static const struct wp_presentation_feedback_listener fb_listener = {fb_sync_output, fb_presented, fb_discarded};

static void draw(void);
static void frame_done(void *d, struct wl_callback *cb, uint32_t time)
{
    wl_callback_destroy(cb);
    draw();
}
static const struct wl_callback_listener frame_listener = {frame_done};

// Give the compositor the other of the two pictures, and ask to hear when it is shown and when
// the next one is wanted.
static void draw(void)
{
    cur ^= 1;
    wl_surface_attach(surface, buffers[cur], 0, 0);
    wl_surface_damage_buffer(surface, 0, 0, 1, 1);
    wl_callback_add_listener(wl_surface_frame(surface), &frame_listener, NULL);
    wp_presentation_feedback_add_listener(wp_presentation_feedback(presentation, surface), &fb_listener, NULL);
    wl_surface_commit(surface);
}

static int configured;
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

int main(void)
{
    setvbuf(stdout, NULL, _IOLBF, 0);
    struct wl_display *dpy = wl_display_connect(NULL);
    if (!dpy)
        return fprintf(stderr, "refresh-probe: no Wayland display\n"), 1;
    struct wl_registry *reg = wl_display_get_registry(dpy);
    wl_registry_add_listener(reg, &registry_listener, NULL);
    wl_display_roundtrip(dpy);
    if (!compositor || !shm || !layer_shell || !presentation)
        return fprintf(stderr, "refresh-probe: the compositor lacks layer-shell or presentation-time\n"), 1;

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
