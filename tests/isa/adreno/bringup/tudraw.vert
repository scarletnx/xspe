#version 450
// tudraw.c's vertex stage: the position as given, the colour and the texture coordinate passed on
layout(location = 0) in vec4 pos;
layout(location = 1) in vec4 col;
layout(location = 0) out vec4 vcol;
layout(location = 1) out vec2 vuv;
void main() { gl_Position = pos; vcol = col; vuv = pos.xy * 0.5 + 0.5; }
