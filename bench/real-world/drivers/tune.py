"""A tune, for the decoders of sound: ten seconds of two-voiced 16-bit
stereo with a little noise, written to the .wav named."""
import math
import struct
import sys
import wave

RATE, SECONDS = 22050, 10
NOTES = [262, 330, 392, 523, 440, 349, 294, 392, 330, 262]
count = RATE * SECONDS
out, seed = bytearray(), 1
for i in range(count):
    f, t = NOTES[i * len(NOTES) // count], i / RATE
    e = math.exp(-3 * ((t * 2) % 1))
    seed = (seed * 1103515245 + 12345) & 0x7FFFFFFF
    left = 9000 * e * math.sin(2 * math.pi * f * t) + 3000 * e * math.sin(4 * math.pi * f * t)
    right = 8000 * e * math.sin(2 * math.pi * f * t + 0.4)
    out += struct.pack("<hh", int(left + (seed >> 16) % 60 - 30), int(right + (seed >> 12) % 50 - 25))
with wave.open(sys.argv[1], "wb") as w:
    w.setnchannels(2)
    w.setsampwidth(2)
    w.setframerate(RATE)
    w.writeframes(bytes(out))
