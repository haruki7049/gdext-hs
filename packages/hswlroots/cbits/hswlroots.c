// The part of the bindings which Haskell cannot express: listeners on signals,
// and access to the fields of the structs of wlroots.

#include <stdlib.h>
#include <time.h>
#include <xkbcommon/xkbcommon.h>

#include <wlr/interfaces/wlr_keyboard.h>
#include <wlr/render/pixman.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_subcompositor.h>
#include <wlr/types/wlr_xdg_shell.h>

#include "hswlroots.h"

// Listeners ---------------------------------------------------------------------

typedef void (*hswlr_callback)(void *context, void *data);

struct hswlr_listener {
  struct wl_listener listener;
  hswlr_callback callback;
  void *context;
};

static void hswlr_notify(struct wl_listener *listener, void *data) {
  struct hswlr_listener *self = wl_container_of(listener, self, listener);
  self->callback(self->context, data);
}

struct hswlr_listener *hswlr_listen(struct wl_signal *signal,
                                    hswlr_callback callback, void *context) {
  struct hswlr_listener *self = calloc(1, sizeof *self);
  if (!self)
    return NULL;
  self->listener.notify = hswlr_notify;
  self->callback = callback;
  self->context = context;
  wl_signal_add(signal, &self->listener);
  return self;
}

// Safe to call from inside the callback of the listener itself.
void hswlr_unlisten(struct hswlr_listener *self) {
  wl_list_remove(&self->listener.link);
  free(self);
}

// A signal which is not part of wlroots, for tests.
struct wl_signal *hswlr_signal_new(void) {
  struct wl_signal *signal = calloc(1, sizeof *signal);
  if (signal)
    wl_signal_init(signal);
  return signal;
}

void hswlr_signal_emit(struct wl_signal *signal, void *data) {
  wl_signal_emit(signal, data);
}

void hswlr_signal_free(struct wl_signal *signal) { free(signal); }

// Renderer, compositor and shells -------------------------------------------------

struct wlr_renderer *hswlr_pixman_renderer_create(void) {
  return wlr_pixman_renderer_create();
}

// Surfaces ------------------------------------------------------------------------

struct wl_signal *hswlr_surface_commit(struct wlr_surface *surface) {
  return &surface->events.commit;
}
struct wl_signal *hswlr_surface_map(struct wlr_surface *surface) {
  return &surface->events.map;
}
struct wl_signal *hswlr_surface_unmap(struct wlr_surface *surface) {
  return &surface->events.unmap;
}
struct wl_signal *hswlr_surface_destroy(struct wlr_surface *surface) {
  return &surface->events.destroy;
}
int hswlr_surface_mapped(struct wlr_surface *surface) { return surface->mapped; }

void hswlr_surface_send_frame_done(struct wlr_surface *surface) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  wlr_surface_send_frame_done(surface, &now);
}

// Size of the texture of the surface, or 0 if the surface has none.
int hswlr_surface_texture_size(struct wlr_surface *surface, uint32_t *width,
                               uint32_t *height) {
  struct wlr_texture *texture = wlr_surface_get_texture(surface);
  if (!texture)
    return 0;
  *width = texture->width;
  *height = texture->height;
  return 1;
}

// DRM_FORMAT_ABGR8888, which is the bytes R, G, B, A in memory.
#define HSWLR_FORMAT_ABGR8888 0x34324241u

// Reads the pixels of the surface as RGBA bytes, row after row, `stride` bytes
// apart.
int hswlr_surface_read_rgba(struct wlr_surface *surface, uint8_t *data,
                            uint32_t stride) {
  struct wlr_texture *texture = wlr_surface_get_texture(surface);
  if (!texture)
    return 0;
  struct wlr_texture_read_pixels_options options = {
      .data = data,
      .format = HSWLR_FORMAT_ABGR8888,
      .stride = stride,
  };
  return wlr_texture_read_pixels(texture, &options);
}

// xdg-shell ---------------------------------------------------------------------

struct wl_signal *hswlr_xdg_shell_new_toplevel(struct wlr_xdg_shell *shell) {
  return &shell->events.new_toplevel;
}
struct wl_signal *hswlr_xdg_toplevel_destroy(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->events.destroy;
}
struct wl_signal *hswlr_xdg_toplevel_set_title(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->events.set_title;
}
struct wlr_surface *hswlr_xdg_toplevel_surface(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->base->surface;
}
const char *hswlr_xdg_toplevel_title(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->title;
}
// Whether the commit is the first one, which has to be answered with a
// configure event.
int hswlr_xdg_toplevel_initial_commit(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->base->initial_commit;
}

// Seat ----------------------------------------------------------------------------

struct hswlr_keyboard {
  struct wlr_keyboard keyboard;
  struct wlr_seat *seat;
  struct wl_listener key;
  struct wl_listener modifiers;
};

static void hswlr_keyboard_on_key(struct wl_listener *listener, void *data) {
  struct hswlr_keyboard *self = wl_container_of(listener, self, key);
  struct wlr_keyboard_key_event *event = data;
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_key(self->seat, event->time_msec, event->keycode,
                               event->state);
}

static void hswlr_keyboard_on_modifiers(struct wl_listener *listener, void *data) {
  struct hswlr_keyboard *self = wl_container_of(listener, self, modifiers);
  (void)data;
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_modifiers(self->seat, &self->keyboard.modifiers);
}

static const struct wlr_keyboard_impl hswlr_keyboard_impl = {
    .name = "hswlroots-keyboard",
};

// A keyboard which the compositor itself drives, with the default keymap.
struct hswlr_keyboard *hswlr_keyboard_create(struct wlr_seat *seat) {
  struct hswlr_keyboard *self = calloc(1, sizeof *self);
  if (!self)
    return NULL;
  struct xkb_context *context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
  struct xkb_keymap *keymap =
      context ? xkb_keymap_new_from_names(context, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS)
              : NULL;
  if (!keymap) {
    if (context)
      xkb_context_unref(context);
    free(self);
    return NULL;
  }
  wlr_keyboard_init(&self->keyboard, &hswlr_keyboard_impl, hswlr_keyboard_impl.name);
  wlr_keyboard_set_keymap(&self->keyboard, keymap);
  wlr_keyboard_set_repeat_info(&self->keyboard, 25, 600);
  xkb_keymap_unref(keymap);
  xkb_context_unref(context);
  self->seat = seat;
  self->key.notify = hswlr_keyboard_on_key;
  wl_signal_add(&self->keyboard.events.key, &self->key);
  self->modifiers.notify = hswlr_keyboard_on_modifiers;
  wl_signal_add(&self->keyboard.events.modifiers, &self->modifiers);
  wlr_seat_set_keyboard(seat, &self->keyboard);
  return self;
}

void hswlr_keyboard_destroy(struct hswlr_keyboard *self) {
  wl_list_remove(&self->key.link);
  wl_list_remove(&self->modifiers.link);
  wlr_keyboard_finish(&self->keyboard);
  free(self);
}

// Presses or releases the key with the evdev keycode. The seat hears of it
// through the listeners.
void hswlr_keyboard_key(struct hswlr_keyboard *self, uint32_t time_msec,
                        uint32_t keycode, int pressed) {
  struct wlr_keyboard_key_event event = {
      .time_msec = time_msec,
      .keycode = keycode,
      .update_state = true,
      .state = pressed ? WL_KEYBOARD_KEY_STATE_PRESSED : WL_KEYBOARD_KEY_STATE_RELEASED,
  };
  wlr_keyboard_notify_key(&self->keyboard, &event);
}

// Gives the keyboard focus to the surface.
void hswlr_keyboard_enter(struct hswlr_keyboard *self, struct wlr_surface *surface) {
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_enter(self->seat, surface, self->keyboard.keycodes,
                                 self->keyboard.num_keycodes,
                                 &self->keyboard.modifiers);
}
