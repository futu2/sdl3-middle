#define _GNU_SOURCE
#include <SDL3/SDL_main.h>
#include <SDL3/SDL.h>
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#define REAL(fn) __typeof__(&fn) next = dlsym(RTLD_NEXT, #fn)
static SDL_AppIterate_func iterate;
static int frames, cap;
static unsigned audio_writes, audio_bytes, texture_writes;
static unsigned inputs;
static SDL_JoystickID joystick;
static SDL_Joystick *virtual_joystick;
static SDL_DialogFileCallback dialog_callback;
static void *dialog_userdata;
static const SDL_DialogFileFilter *dialog_filters;
static const char *dialog_location;
static int dialog_phase;
static Uint32 audio_devices[8];
static unsigned audio_device_count;

Uint64 SDLCALL SDL_GetTicks(void) {
    REAL(SDL_GetTicks);
    return getenv("AUDIT_CLOCK") ? (Uint64)frames * 17 : next();
}
Uint64 SDLCALL SDL_GetTicksNS(void) {
    REAL(SDL_GetTicksNS);
    return getenv("AUDIT_CLOCK") ? (Uint64)frames * 17000000 : next();
}
SDL_PowerState SDLCALL SDL_GetPowerInfo(int *seconds, int *percent) {
    const char *example = getenv("AUDIT_EXAMPLE");
    REAL(SDL_GetPowerInfo);
    if (!example || strcmp(example, "misc/power") || !getenv("AUDIT_CLOCK")) return next(seconds, percent);
    if (seconds) *seconds = frames < 8 ? 5432 : -1;
    if (percent) *percent = 73;
    return frames < 20 ? SDL_POWERSTATE_ON_BATTERY : SDL_POWERSTATE_CHARGING;
}
void SDLCALL SDL_ShowOpenFileDialog(SDL_DialogFileCallback cb, void *userdata, SDL_Window *window,
                                   const SDL_DialogFileFilter *filters, int nfilters,
                                   const char *location, bool many) {
    REAL(SDL_ShowOpenFileDialog);
    if (!getenv("AUDIT_IMAGE")) { next(cb, userdata, window, filters, nfilters, location, many); return; }
    dialog_callback = cb;
    dialog_userdata = userdata;
    dialog_filters = nfilters == 2 && many && window ? filters : NULL;
    dialog_location = location;
}
static void inject_mouse(SDL_Renderer *renderer, Uint32 type) {
    SDL_Event event = {0};
    event.type = type;
    event.button.windowID = SDL_GetWindowID(SDL_GetRenderWindow(renderer));
    event.button.button = SDL_BUTTON_LEFT;
    event.button.x = 100;
    event.button.y = 100;
    SDL_PushEvent(&event);
}
/* SDL can call the user from a worker or its event loop. Do not invoke it
 * from RenderPresent: the Haskell port uses an unsafe FFI call for present. */
static void deliver_dialog(void) {
    if (dialog_callback) {
        const char *selected[] = {getenv("AUDIT_IMAGE"), NULL};
        const char *cancelled[] = {NULL};
        bool args_ok = dialog_filters && dialog_location &&
            !strcmp(dialog_filters[0].pattern, "jpg;jpeg") && !strcmp(dialog_filters[1].pattern, "png");
        fprintf(stderr, "audit dialog phase=%d args_ok=%d\n", dialog_phase, args_ok);
        if (!args_ok || dialog_phase == 2) SDL_SetError("audit dialog error");
        dialog_callback(dialog_userdata, !args_ok || dialog_phase == 2 ? NULL : dialog_phase == 1 ? cancelled : selected, 0);
        dialog_callback = NULL;
        ++dialog_phase;
    }
}
bool SDLCALL SDL_PollEvent(SDL_Event *event) {
    REAL(SDL_PollEvent);
    deliver_dialog();
    return next(event);
}
static void inject_scenario(SDL_Renderer *renderer) {
    const char *example = getenv("AUDIT_EXAMPLE");
    if (!example) return;
    if (!strcmp(example, "misc/dialog")) {
        if (frames == 1 || frames == 10 || frames == 20) inject_mouse(renderer, SDL_EVENT_MOUSE_BUTTON_UP);
    }
    if (!strcmp(example, "demo/bytepusher") && frames == 2 && getenv("AUDIT_ROM")) {
        SDL_Event event = {0};
        event.type = SDL_EVENT_DROP_FILE;
        event.drop.windowID = SDL_GetWindowID(SDL_GetRenderWindow(renderer));
        event.drop.data = getenv("AUDIT_ROM");
        SDL_PushEvent(&event);
    }
    if (!strcmp(example, "storage/user") && frames == 3) inject_mouse(renderer, SDL_EVENT_MOUSE_BUTTON_DOWN);
    if (!strcmp(example, "audio/planar-data") && frames == 3) {
        SDL_Event event = {0};
        event.type = SDL_EVENT_MOUSE_BUTTON_DOWN;
        event.button.windowID = SDL_GetWindowID(SDL_GetRenderWindow(renderer));
        event.button.button = SDL_BUTTON_LEFT;
        event.button.x = 110; event.button.y = 180;
        SDL_PushEvent(&event);
    }
    if (!strcmp(example, "pen/drawing-lines") && frames >= 2 && frames <= 7) {
        SDL_Event event = {0};
        SDL_WindowID id = SDL_GetWindowID(SDL_GetRenderWindow(renderer));
        if (frames == 2 || frames == 7) {
            event.type = SDL_EVENT_PEN_AXIS;
            event.paxis.windowID = id; event.paxis.which = 1;
            event.paxis.axis = SDL_PEN_AXIS_PRESSURE;
            event.paxis.value = frames == 2 ? 0.6f : 0.0f;
        } else {
            event.type = SDL_EVENT_PEN_MOTION;
            event.pmotion.windowID = id; event.pmotion.which = 1;
            event.pmotion.pen_state = SDL_PEN_INPUT_DOWN;
            event.pmotion.x = 100 + 12 * frames; event.pmotion.y = 100 + 8 * frames;
        }
        SDL_PushEvent(&event);
    }
}

static void inject(void) {
    if (getenv("AUDIT_INPUT") && !joystick) {
        SDL_VirtualJoystickDesc desc;
        SDL_INIT_INTERFACE(&desc);
        desc.type = SDL_JOYSTICK_TYPE_GAMEPAD;
        desc.naxes = SDL_GAMEPAD_AXIS_COUNT;
        desc.nbuttons = SDL_GAMEPAD_BUTTON_COUNT;
        desc.nhats = 1;
        desc.name = "Parity test pad";
        joystick = SDL_AttachVirtualJoystick(&desc);
        if (joystick) virtual_joystick = SDL_OpenJoystick(joystick);
    }
    if (virtual_joystick && (inputs == 2 || inputs == 6)) {
        SDL_SetJoystickVirtualAxis(virtual_joystick, 0, inputs == 2 ? 16000 : -16000);
        SDL_SetJoystickVirtualButton(virtual_joystick, 0, inputs == 2);
        SDL_SetJoystickVirtualHat(virtual_joystick, 0, inputs == 2 ? SDL_HAT_UP : SDL_HAT_CENTERED);
    }
    ++inputs;
}
static SDL_AppResult capped(void *state) {
    deliver_dialog();
    SDL_AppResult result = iterate(state);
    if (result == SDL_APP_CONTINUE && ++cap == 30) return SDL_APP_SUCCESS;
    return result;
}
int SDLCALL SDL_EnterAppMainCallbacks(int argc, char *argv[], SDL_AppInit_func init, SDL_AppIterate_func step, SDL_AppEvent_func event, SDL_AppQuit_func quit) {
    REAL(SDL_EnterAppMainCallbacks); iterate=step;
    return next(argc,argv,init,capped,event,quit);
}
bool SDLCALL SDL_RenderPresent(SDL_Renderer *renderer) {
    REAL(SDL_RenderPresent);
    if (++frames == 1 || frames == 10 || frames == 30) {
        SDL_Rect viewport;
        bool has_viewport = SDL_RenderViewportSet(renderer);
        SDL_GetRenderViewport(renderer, &viewport);
        if (has_viewport) SDL_SetRenderViewport(renderer, NULL);
        SDL_Surface *raw = SDL_RenderReadPixels(renderer, NULL);
        if (has_viewport) SDL_SetRenderViewport(renderer, &viewport);
        SDL_Surface *s = raw ? SDL_ConvertSurface(raw, SDL_PIXELFORMAT_RGBA32) : NULL;
        if (s) {
            uint64_t h=14695981039346656037ULL;
            for (int y=0;y<s->h;y++) {
                unsigned char *row=(unsigned char *)s->pixels+y*s->pitch;
                for(int x=0;x<s->w*4;x++) h=(h^row[x])*1099511628211ULL;
            }
            fprintf(stderr,"audit frame=%d size=%dx%d hash=%016llx\n",frames,s->w,s->h,(unsigned long long)h);
            const char *path=getenv("AUDIT_PIXELS");
            if (path && frames==1) SDL_SaveBMP(s,path);
            SDL_DestroySurface(s);
        }
        if (raw) SDL_DestroySurface(raw);
    }
    inject();
    inject_scenario(renderer);
    return next(renderer);
}
bool SDLCALL SDL_UpdateTexture(SDL_Texture *texture,const SDL_Rect *rect,const void *pixels,int pitch) {
    REAL(SDL_UpdateTexture); bool ok=next(texture,rect,pixels,pitch); texture_writes+=ok; return ok;
}
static void track_audio_device(SDL_AudioStream *stream) {
    Uint32 device = SDL_GetAudioStreamDevice(stream);
    for (unsigned i = 0; i < audio_device_count; ++i) if (audio_devices[i] == device) return;
    if (audio_device_count < SDL_arraysize(audio_devices)) audio_devices[audio_device_count++] = device;
}
static unsigned planar_writes;
bool SDLCALL SDL_PutAudioStreamPlanarData(SDL_AudioStream *stream, const void * const *buffers, int channels, int frames) {
    REAL(SDL_PutAudioStreamPlanarData);
    bool ok = next(stream, buffers, channels, frames);
    if (ok) { ++planar_writes; track_audio_device(stream); }
    return ok;
}
bool SDLCALL SDL_PutAudioStreamData(SDL_AudioStream *stream,const void *buffer,int bytes) {
    REAL(SDL_PutAudioStreamData); bool ok=next(stream,buffer,bytes); if(ok) {++audio_writes; audio_bytes+=bytes; track_audio_device(stream); } return ok;
}
__attribute__((destructor)) static void counts(void) {
    fprintf(stderr,"audit present=%d audio_writes=%u audio_bytes=%u texture_writes=%u virtual_pad=%u audio_devices=%u planar=%u\n",frames,audio_writes,audio_bytes,texture_writes,joystick,audio_device_count,planar_writes);
}

/* SDL seeds the global RNG implicitly from time. Give both programs the
 * same seed before their first call, without altering the real-time run. */
static bool rng_seeded;
static void seed_rng(void) {
    if (!rng_seeded && getenv("AUDIT_CLOCK")) { SDL_srand(1729); rng_seeded = true; }
}
Sint32 SDLCALL SDL_rand(Sint32 n) {
    REAL(SDL_rand);
    seed_rng();
    return next(n);
}
float SDLCALL SDL_randf(void) {
    REAL(SDL_randf);
    seed_rng();
    return next();
}
