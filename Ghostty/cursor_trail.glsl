// Cursor trail for Ghostty.
//
// When the cursor jumps, a fading streak in the cursor color sweeps from the
// old position to the new one. Stands in for iTerm2's "Animate Movement".

const float DURATION = 0.25;   // Seconds the trail stays visible.
const float OPACITY = 0.6;     // Peak opacity of the trail.
const float MIN_JUMP = 0.75;   // Shortest jump that leaves a trail, in cell heights.

void mainImage(out vec4 fragColor, in vec2 fragCoord) {
    fragColor = texture(iChannel0, fragCoord / iResolution.xy);

    // The cursor's xy is its top-left corner and Y points up.
    vec2 hs = iCurrentCursor.zw * 0.5;
    vec2 cur = iCurrentCursor.xy + vec2(hs.x, -hs.y);
    vec2 prev = iPreviousCursor.xy + vec2(hs.x, -hs.y);

    float progress = clamp((iTime - iTimeCursorChange) / DURATION, 0.0, 1.0);
    if (progress >= 1.0) return;
    if (distance(cur, prev) < MIN_JUMP * iCurrentCursor.w) return;

    // Leave the cursor cell itself alone so the character under it stays readable.
    vec2 fromCur = abs(fragCoord - cur);
    if (fromCur.x <= hs.x && fromCur.y <= hs.y) return;

    // The tail starts at the old position and catches up with the cursor.
    float ease = 1.0 - pow(1.0 - progress, 3.0);
    vec2 tail = mix(prev, cur, ease);
    vec2 seg = cur - tail;
    vec2 rel = fragCoord - tail;

    // The trail is the cursor rectangle swept from the tail to the cursor.
    // A pixel is inside when some t in [0, 1] puts the rectangle over it.
    float t0 = 0.0;
    float t1 = 1.0;
    if (abs(seg.x) < 0.001) {
        if (abs(rel.x) > hs.x) return;
    } else {
        float a = (rel.x - hs.x) / seg.x;
        float b = (rel.x + hs.x) / seg.x;
        t0 = max(t0, min(a, b));
        t1 = min(t1, max(a, b));
    }
    if (abs(seg.y) < 0.001) {
        if (abs(rel.y) > hs.y) return;
    } else {
        float a = (rel.y - hs.y) / seg.y;
        float b = (rel.y + hs.y) / seg.y;
        t0 = max(t0, min(a, b));
        t1 = min(t1, max(a, b));
    }
    if (t0 > t1) return;

    // Fainter toward the tail, and fading out as a whole over time.
    float t = 0.5 * (t0 + t1);
    float alpha = OPACITY * (1.0 - progress) * mix(0.15, 1.0, t);
    fragColor = mix(fragColor, vec4(iCurrentCursorColor.rgb, 1.0), alpha);
}
