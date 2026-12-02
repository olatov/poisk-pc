#version 330

in vec2 fragTexCoord;
out vec4 finalColor;

uniform sampler2D texture0;
uniform int enableScanlines;
uniform float lines;          // Number of vertical lines (e.g. 200)

void main() {
    vec4 color = texture(texture0, fragTexCoord);

    float brightness = dot(color.rgb, vec3(0.299, 0.587, 0.114));

    if (enableScanlines != 0) {
        float y = fragTexCoord.y * lines;

        if (brightness < 0.05) {
            // For pure black, add a bit of "noise" glow
            color.rgb = vec3(0.05);
        } else

        // If even line, darken
        if (int(floor(y)) % 2 == 0) {
            color.rgb *= 0.9;
        }
    }

    finalColor = color;
}
