#version 450
layout(location = 0) in vec3 inPos;
layout(location = 0) out vec3 color;

struct Asteroid {
    vec4 pos;
    vec4 vel;
};
layout(std430, set = 0, binding = 0) readonly buffer Bodies {
    Asteroid asteroids[];
};
layout(std140, set = 1, binding = 0) uniform Camera {
    mat4 viewProjection;
};

void main() {
    vec3 offset = asteroids[gl_InstanceIndex].pos.xyz;
    gl_Position = viewProjection * vec4(offset + 8.0 * inPos, 1.0);
    float shade = clamp(1.0 - (length(offset) - 300.0) / 900.0, 0.25, 1.0);
    color = vec3(0.85, 0.88, 0.95) * shade;
}
