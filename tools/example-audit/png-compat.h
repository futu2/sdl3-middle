#include <SDL3/SDL.h>
static inline SDL_Texture *SDL_LoadTexture_IO(SDL_Renderer *renderer, SDL_IOStream *src, bool closeio) {
    SDL_Surface *surface = SDL_LoadPNG_IO(src, closeio);
    if (!surface) return NULL;
    SDL_Texture *texture = SDL_CreateTextureFromSurface(renderer, surface);
    SDL_DestroySurface(surface);
    return texture;
}
static inline SDL_Texture *SDL_LoadTexture(SDL_Renderer *renderer, const char *filename) {
    return SDL_LoadTexture_IO(renderer, SDL_IOFromFile(filename, "rb"), true);
}
