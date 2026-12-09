#version 450
// tudraw.c's fragment stage: the interpolated colour times a 2x2 texture's texel (nearest)
layout(location = 0) in vec4 vcol;
layout(location = 1) in vec2 vuv;
layout(location = 0) out vec4 o;
layout(set = 0, binding = 0) uniform sampler2D tex;
void main() { o = vcol * texture(tex, vuv); }
