/* Dual-path SDL2 window glue for Linux-hosted CuBit Icon Studio.
 *
 * Primary path: hardware-accelerated SDL_Renderer + over-allocated streaming
 * SDL_Texture (RGB888/XRGB8888, vsync disabled) so interactive window resizing
 * performs ZERO wl_shm/XShm or GPU texture reallocations during drag.
 *
 * Fallback path (e.g. inside Nix dev shells without host GPU ICDs):
 * SDL_GetWindowSurface + SDL_UpdateWindowSurface, automatically falling back
 * to the x11 video driver if Wayland software surfaces are unavailable. */
#include <SDL2/SDL.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

enum icon_sdl_kind {
  ICON_SDL_NONE   = 0,
  ICON_SDL_KEY    = 1,
  ICON_SDL_DOWN   = 2,
  ICON_SDL_UP     = 3,
  ICON_SDL_MOVE   = 4,
  ICON_SDL_RESIZE = 5,
  ICON_SDL_QUIT   = 6,
  ICON_SDL_TEXT   = 7,
  ICON_SDL_KEYUP  = 8
};

struct icon_sdl_event {
  int32_t kind;
  int32_t scancode;
  int32_t shift, control, alt;
  int32_t x, y;
  int32_t button;
  uint32_t time_ms;
  int32_t text_len;
  char text[32];
};

static SDL_Window   *window   = NULL;
static SDL_Renderer *renderer = NULL;
static SDL_Texture  *texture  = NULL;
static uint32_t     *fb       = NULL;
static int           fb_cap   = 0;
static int           tex_w    = 0;
static int           tex_h    = 0;
static int           cur_w    = 0;
static int           cur_h    = 0;
static int           use_gpu  = 0;

static int round_up_256(int v) {
  return (v + 255) & ~255;
}

static int ensure_gpu_backing(int w, int h) {
  if (w <= 0 || h <= 0) return 0;
  int needed = w * h;
  if (needed > fb_cap) {
    int new_cap = needed + needed / 2;
    uint32_t *next = (uint32_t *)realloc(fb, (size_t)new_cap * sizeof(uint32_t));
    if (!next) return 0;
    fb = next;
    fb_cap = new_cap;
  }
  if (!texture || w > tex_w || h > tex_h) {
    int nw = round_up_256(w > tex_w ? w : tex_w);
    int nh = round_up_256(h > tex_h ? h : tex_h);
    if (nw < 1536) nw = 1536;
    if (nh < 1024) nh = 1024;
    if (texture) {
      SDL_DestroyTexture(texture);
      texture = NULL;
    }
    texture = SDL_CreateTexture(renderer, SDL_PIXELFORMAT_RGB888,
                                SDL_TEXTUREACCESS_STREAMING, nw, nh);
    if (!texture) return 0;
    SDL_SetTextureBlendMode(texture, SDL_BLENDMODE_NONE);
    tex_w = nw;
    tex_h = nh;
  }
  cur_w = w;
  cur_h = h;
  return 1;
}

static int try_open_window(int width, int height) {
  window = SDL_CreateWindow("CuBit Icon Studio (.cvif)",
                            SDL_WINDOWPOS_UNDEFINED, SDL_WINDOWPOS_UNDEFINED,
                            width, height, SDL_WINDOW_RESIZABLE);
  if (!window) return 0;
  SDL_SetWindowMinimumSize(window, 780, 500);

  /* Try hardware-accelerated renderer first (zero-realloc texture resize). */
  SDL_SetHint(SDL_HINT_RENDER_VSYNC, "0");
  renderer = SDL_CreateRenderer(window, -1, SDL_RENDERER_ACCELERATED);
  if (renderer) {
    if (ensure_gpu_backing(width, height)) {
      use_gpu = 1;
      SDL_StartTextInput();
      return 1;
    }
    SDL_DestroyRenderer(renderer);
    renderer = NULL;
  }

  /* Fall back to window framebuffer surface (works in Nix shells without GPU ICD). */
  use_gpu = 0;
  SDL_Surface *s = SDL_GetWindowSurface(window);
  if (s && s->format->BytesPerPixel == 4) {
    SDL_StartTextInput();
    return 1;
  }

  SDL_DestroyWindow(window);
  window = NULL;
  return 0;
}

int icon_sdl_open(int width, int height) {
  if (SDL_Init(SDL_INIT_VIDEO) == 0) {
    if (try_open_window(width, height)) return 1;
    SDL_Quit();
  }
  /* If default driver (e.g. sdl2-compat Wayland) lacks both GPU renderer and
   * software framebuffer support, retry on x11/XWayland. */
  SDL_SetHint(SDL_HINT_VIDEODRIVER, "x11");
  if (SDL_Init(SDL_INIT_VIDEO) == 0) {
    if (try_open_window(width, height)) return 1;
    SDL_Quit();
  }
  return 0;
}

int icon_sdl_surface(void **pixels, int *width, int *height, int *pitch) {
  if (!window) return 0;
  if (use_gpu) {
    int w = 0, h = 0;
    SDL_GetWindowSize(window, &w, &h);
    if (!ensure_gpu_backing(w, h)) return 0;
    *pixels = fb;
    *width  = cur_w;
    *height = cur_h;
    *pitch  = cur_w * 4;
    return 1;
  }
  SDL_Surface *s = SDL_GetWindowSurface(window);
  if (!s || s->format->BytesPerPixel != 4) return 0;
  *pixels = s->pixels;
  *width  = s->w;
  *height = s->h;
  *pitch  = s->pitch;
  return 1;
}

void icon_sdl_present(void) {
  if (!window) return;
  if (use_gpu) {
    if (!renderer || !texture || !fb || cur_w <= 0 || cur_h <= 0) return;
    SDL_Rect src = { 0, 0, cur_w, cur_h };
    SDL_UpdateTexture(texture, &src, fb, cur_w * 4);
    SDL_RenderCopy(renderer, texture, &src, NULL);
    SDL_RenderPresent(renderer);
  } else {
    SDL_UpdateWindowSurface(window);
  }
}

int icon_sdl_next(struct icon_sdl_event *e, int timeout_ms) {
  SDL_Event ev;
  int first = 1;
  for (;;) {
    memset(e, 0, sizeof *e);
    int ok = (first && timeout_ms > 0)
               ? SDL_WaitEventTimeout(&ev, timeout_ms)
               : SDL_PollEvent(&ev);
    first = 0;
    if (!ok) return 0;

    e->time_ms = ev.common.timestamp;
    switch (ev.type) {
    case SDL_QUIT:
      e->kind = ICON_SDL_QUIT;
      return 1;
    case SDL_KEYDOWN:
    case SDL_KEYUP:
      e->kind = ev.type == SDL_KEYDOWN ? ICON_SDL_KEY : ICON_SDL_KEYUP;
      e->scancode = ev.key.keysym.scancode;
      e->shift = (ev.key.keysym.mod & KMOD_SHIFT) != 0;
      e->control = (ev.key.keysym.mod & KMOD_CTRL) != 0;
      e->alt = (ev.key.keysym.mod & KMOD_ALT) != 0;
      return 1;
    case SDL_TEXTINPUT: {
      size_t n = strlen(ev.text.text);
      if (n > sizeof(e->text) - 1) n = sizeof(e->text) - 1;
      e->kind = ICON_SDL_TEXT;
      e->text_len = (int32_t)n;
      memcpy(e->text, ev.text.text, n);
      return 1;
    }
    case SDL_MOUSEBUTTONDOWN:
    case SDL_MOUSEBUTTONUP:
      e->kind = ev.type == SDL_MOUSEBUTTONDOWN ? ICON_SDL_DOWN : ICON_SDL_UP;
      e->x = ev.button.x;
      e->y = ev.button.y;
      e->button = ev.button.button;
      return 1;
    case SDL_MOUSEMOTION:
      e->kind = ICON_SDL_MOVE;
      e->x = ev.motion.x;
      e->y = ev.motion.y;
      return 1;
    case SDL_WINDOWEVENT:
      if (ev.window.event == SDL_WINDOWEVENT_SIZE_CHANGED ||
          ev.window.event == SDL_WINDOWEVENT_EXPOSED) {
        e->kind = ICON_SDL_RESIZE;
        return 1;
      }
      break;
    default:
      break;
    }
  }
}

void icon_sdl_close(void) {
  if (window) SDL_StopTextInput();
  if (texture) { SDL_DestroyTexture(texture); texture = NULL; }
  if (renderer) { SDL_DestroyRenderer(renderer); renderer = NULL; }
  if (window) { SDL_DestroyWindow(window); window = NULL; }
  free(fb);
  fb = NULL;
  fb_cap = 0;
  tex_w = 0;
  tex_h = 0;
  cur_w = 0;
  cur_h = 0;
  use_gpu = 0;
  SDL_Quit();
}
