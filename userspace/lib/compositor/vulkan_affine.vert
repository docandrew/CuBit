#version 450
void main() {
    // Single fullscreen triangle (verts 0..2) eliminates diagonal helper-quad
    // overdraw across 4K; verts 3..5 degenerate-clip for legacy 6-vert callers.
    const vec2 positions[3] = vec2[3](vec2(-1,-1), vec2(3,-1), vec2(-1,3));
    gl_Position = (gl_VertexIndex < 3) ? vec4(positions[gl_VertexIndex], 0, 1) : vec4(0, 0, 2, 1);
}
