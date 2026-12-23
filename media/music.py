"""Makes the music of the video, from nothing but arithmetic: a small game tune
with drums, a bass, fast broken chords and a synth lead, in the dorian mode of D.
The clicks and the typing in the clips get their own small sounds.

    python3 music.py clips clips/music.wav
"""
import sys
import wave
from functools import lru_cache
import numpy as np
import story

RATE = 44100
STEP = story.BEAT / 4                   # a sixteenth note
rng = np.random.default_rng(11)
STARTS, BEATS = story.scene_starts()
BARS = BEATS // 4
LENGTH = int((BEATS * story.BEAT + 0.5) * RATE)
bus = {name: np.zeros((LENGTH, 2)) for name in ("drums", "low", "chords", "lead", "small")}


def hz(note):
    return 440.0 * 2 ** ((note - 69) / 12)


def clock(seconds):
    return np.arange(int(seconds * RATE)) / RATE


def shape(t, attack, release):
    return np.minimum(1, t / attack) * np.minimum(1, (t[-1] - t) / release)


def add(where, sound, step, volume, side=0.0):
    """Mix SOUND in at STEP sixteenths from the start; SIDE is -1 for left, 1 for right."""
    swing = 0.012 if int(step) % 2 else 0
    i = int((step * STEP + swing) * RATE)
    sound = sound[:max(0, LENGTH - i)]
    angle = (side + 1) * np.pi / 4
    bus[where][i:i + len(sound), 0] += sound * volume * np.cos(angle) * 1.414
    bus[where][i:i + len(sound), 1] += sound * volume * np.sin(angle) * 1.414


# --- the instruments -------------------------------------------------------------

@lru_cache(None)
def wave_of(note, seconds, kind, cutoff, closing=0.0, detune=0.0, vibrato=0.0):
    """A synth voice made of its overtones, so that it never sounds harsh.
    CUTOFF darkens it, and with CLOSING it gets darker while it sounds."""
    t = clock(seconds)
    f = hz(note) * (1 + detune)
    phase = 2 * np.pi * f * t
    if vibrato:                         # comes in late, as a player would do it
        phase += vibrato * np.sin(2 * np.pi * 5.2 * t) * np.clip((t - 0.22) / 0.3, 0, 1) * f / 30
    s = np.zeros_like(t)
    for k in range(1, 60):
        if k * f > 11000:
            break
        a = {"saw": 1 / k, "pulse": np.sin(np.pi * k * 0.27) / k * 1.3, "square": (k % 2) / k * 1.2,
             "triangle": (k % 2) * (-1) ** (k // 2) / k ** 2}[kind]
        a /= np.sqrt(1 + (k * f / cutoff) ** 4)
        if abs(a) > 1e-4:
            s += a * np.sin(k * phase) * (np.exp(-t * closing * k * f / 900) if closing else 1)
    return s


@lru_cache(None)
def bass(note, seconds):
    t = clock(seconds)
    s = 0.75 * wave_of(note, seconds, "saw", 520, 2.2) + 0.9 * np.sin(2 * np.pi * hz(note) * t)
    return np.tanh(1.3 * s) * np.exp(-t * 1.2) * shape(t, 0.004, 0.03)


@lru_cache(None)
def pluck(note, bright):
    t = clock(0.42)
    return wave_of(note, 0.42, "pulse", 700 + 3200 * bright, 5.0) * np.exp(-t * 8.5) * shape(t, 0.002, 0.05)


@lru_cache(None)
def lead(note, seconds):
    t = clock(seconds + 0.12)
    s = (wave_of(note, seconds + 0.12, "square", 2300, 0, 0.0, 0.35)
         + 0.6 * wave_of(note, seconds + 0.12, "saw", 1900, 0, 0.0035, 0.35))
    return s * shape(t, 0.012, 0.11) * (0.72 + 0.28 * np.exp(-t * 6))


@lru_cache(None)
def pad(notes, seconds, bright):
    t = clock(seconds)
    s = sum(wave_of(n, seconds, "saw", bright, 0, d) for n in notes for d in (-0.004, 0.0, 0.0045))
    return s * shape(t, 0.12, 0.35)


def filtered(noise, low, high):
    f = np.fft.rfftfreq(len(noise), 1 / RATE)
    keep = 1 / np.sqrt(1 + (low / np.maximum(f, 1)) ** 6) / np.sqrt(1 + (f / high) ** 6)
    return np.fft.irfft(np.fft.rfft(noise) * keep, len(noise))


def drum_kick():
    t = clock(0.32)
    return np.sin(2 * np.pi * (47 * t + 105 / 34 * (1 - np.exp(-34 * t)))) * np.exp(-t * 10) * shape(t, 0.001, 0.05)


def drum_snare():
    t = clock(0.24)
    noise = filtered(rng.uniform(-1, 1, len(t)), 1100, 7800)
    return (1.5 * noise * np.exp(-t * 19) + 0.5 * np.sin(2 * np.pi * 186 * t) * np.exp(-t * 28)) * shape(t, 0.001, 0.03)


def drum_hat(length):
    t = clock(length)
    return filtered(rng.uniform(-1, 1, len(t)), 6500, 13000) * np.exp(-t * 5 / length) * shape(t, 0.001, 0.01)


KICK, SNARE, HAT, OPEN = drum_kick(), drum_snare(), drum_hat(0.06), drum_hat(0.24)

# --- the tune ----------------------------------------------------------------------

# a chord: its bass note, the notes of the pad, the notes of the broken chord
Dm = 38, (57, 60, 64, 65), (62, 65, 69, 72, 76)
F = 41, (57, 60, 64, 67), (60, 65, 69, 72, 76)
C = 36, (55, 60, 62, 64), (60, 64, 67, 72, 74)
G = 43, (55, 59, 62, 64), (59, 62, 67, 71, 74)
Bb = 34, (58, 62, 65, 69), (62, 65, 70, 74, 77)
Am = 33, (57, 60, 64, 67), (60, 64, 69, 72, 76)
Gm = 31, (58, 62, 65, 69), (58, 62, 67, 70, 77)
VERSE, CHORUS, NIGHT = [Dm, F, C, G], [Bb, C, Dm, Am], [Gm, Bb, Dm, C]

# melodies, one list per bar: (step, note, length in steps)
VERSE_TUNE = [[(0, 69, 3), (3, 72, 3), (6, 74, 5), (12, 77, 2), (14, 76, 2)], [(0, 72, 6), (6, 69, 2), (8, 67, 3), (11, 69, 5)],
              [(0, 67, 3), (3, 72, 3), (6, 74, 4), (10, 76, 4), (14, 79, 2)], [(0, 76, 6), (6, 74, 2), (8, 71, 7)]]
CHORUS_TUNE = [[(0, 74, 3), (3, 77, 3), (6, 81, 6), (12, 79, 4)], [(0, 79, 3), (3, 76, 3), (6, 72, 4), (10, 74, 5)],
               [(0, 77, 3), (3, 76, 3), (6, 74, 6), (12, 69, 3)], [(0, 72, 6), (6, 74, 2), (8, 76, 7)]]
NIGHT_TUNE = [[(4, 74, 10)], [(0, 77, 6), (8, 74, 7)], [(4, 76, 4), (8, 72, 7)], [(0, 74, 3), (3, 72, 3), (6, 67, 9)]]
ORDER = [0, 2, 1, 3, 2, 4, 3, 1, 0, 2, 4, 3, 2, 1, 3, 2]          # how the chord is broken
LOUD = [1, .45, .55, 1, .45, .55, 1, .45, .6, 1, .45, .55, 1, .5, .85, .5]
BASSLINE = [(0, 0, 2), (3, 0, 2), (6, 12, 1), (8, 0, 2), (10, 7, 1), (11, 0, 2), (14, 12, 1), (15, 10, 1)]


def groove(at, energy, fill):
    for k in (0, 6, 10) if energy > 1 else (0, 10):
        add("drums", KICK, at + k, 0.62)
        kicks.append(at + k)
    for k in (4, 12):
        add("drums", SNARE, at + k, 0.26, 0.05)
    for k in range(16):
        if energy > 1 or k % 2 == 0:
            add("drums", OPEN if k == 14 else HAT, at + k, (0.15, 0.05, 0.10, 0.06)[k % 4], 0.3)
    if fill:
        for k, v in ((13, .12), (14, .17), (15, .22)):
            add("drums", SNARE, at + k, v, -0.2)


def arpeggio(at, notes, bright, volume, every=1):
    for k in range(0, 16, every):
        add("chords", pluck(notes[ORDER[k]] + 12, bright), at + k, volume * LOUD[k], 0.45 if k % 2 else -0.45)


def melody(at, tune, volume, above=None):
    for k, note, long in tune:
        add("lead", lead(note, long * STEP), at + k, volume, 0.08)
        if above:                       # a second voice, a sixth below
            add("lead", lead(note - above, long * STEP), at + k, volume * 0.45, -0.4)


kicks = []
play = {}                               # how many bars each part has played so far
for bar in range(BARS):
    at, beat = 16 * bar, 4 * bar
    scene = max(i for i, s in enumerate(STARTS) if s <= beat)
    name, bars = story.SCENES[scene][:2]
    inside = bar - STARTS[scene] // 4
    part = {"intro": "intro", "special": "break", "next": "break", "code": "chorus", "live": "chorus", "yours": "chorus",
            "future": "night", "help": "final", "end": "final"}.get(name, "verse")
    n = play.get(part, 0)
    play[part] = n + 1
    if part == "intro":
        low, wide, notes = VERSE[(n + 1) % 4] if n else VERSE[0]
        add("chords", pad(wide, 16 * STEP, 900), at, 0.030)
        arpeggio(at, notes, 0.12 + 0.2 * n, 0.10 + 0.03 * n)
        if n:
            add("low", bass(low, 14 * STEP), at, 0.24)
        if n == bars - 1:
            for k in range(8, 16):
                add("drums", SNARE, at + k, 0.03 + 0.022 * (k - 8), -0.1)
    elif part == "break":
        low, wide, notes = (Bb, C)[inside % 2]
        add("chords", pad(wide, 16 * STEP, 1500), at, 0.036)
        add("low", bass(low, 15 * STEP), at, 0.26)
        arpeggio(at, notes, 0.15 + 0.3 * inside, 0.10, 2 - inside % 2)
        if inside == bars - 1 and name == "special":
            for k in (8, 10, 12, 13, 14, 15):
                add("drums", SNARE, at + k, 0.07 + 0.02 * (k - 8), -0.1)
    elif part == "night":               # slow and wide, for looking at the future
        low, wide, notes = NIGHT[n % 4]
        add("chords", pad(tuple(x + 12 for x in wide[1:]) + wide[:1], 16 * STEP, 1300), at, 0.034)
        add("low", bass(low, 7 * STEP), at, 0.28)
        add("low", bass(low, 5 * STEP), at + 10, 0.20)
        arpeggio(at, notes, 0.3, 0.085, 2)
        add("drums", KICK, at, 0.5)
        kicks.append(at)
        add("drums", SNARE, at + 8, 0.16)
        for k in range(2, 16, 4):
            add("drums", HAT, at + k, 0.09, 0.3)
        melody(at, NIGHT_TUNE[n % 4], 0.050)
    elif bar == BARS - 1:               # the last chord rings out
        add("chords", pad((57, 60, 64, 65, 72), 2.2, 1700) * np.exp(-clock(2.2) * 1.3), at, 0.05)
        add("low", bass(38, 2.0), at, 0.34)
        add("drums", KICK, at, 0.62)
        for i, note in enumerate((62, 65, 69, 72, 76, 81)):
            add("chords", pluck(note + 12, 0.6), at + i * 0.7, 0.14, (i % 3 - 1) * 0.5)
    else:
        chorus = part == "chorus" and n < 8 or part == "final" and n >= 4 or part == "verse" and n >= 12
        low, wide, notes = (CHORUS if chorus else VERSE)[n % 4]
        last = inside == bars - 1
        groove(at, 1 if part == "verse" and n < 2 else 2, last)
        for k, up, long in BASSLINE:
            add("low", bass(low + up, long * STEP * 0.95), at + k, 0.30 if k else 0.36)
        add("chords", pad(wide, 16 * STEP, 1900 if chorus else 1300), at, 0.030)
        arpeggio(at, notes, 0.35 + 0.3 * chorus, 0.115)
        if chorus:
            melody(at, CHORUS_TUNE[n % 4], 0.066, 9 if part != "verse" else None)
        elif part != "verse" or n >= 4:
            melody(at, VERSE_TUNE[n % 4], 0.062)

# --- small sounds for what happens on the screen -------------------------------------


def blip(first, last, seconds):
    t = clock(seconds)
    f = first + (last - first) * t / seconds
    return np.sin(2 * np.pi * np.cumsum(f) / RATE) * np.exp(-t * 5 / seconds) * shape(t, 0.001, 0.01)


def tick():
    t = clock(0.03)
    return filtered(rng.uniform(-1, 1, len(t)), 1800, 5200) * np.exp(-t * 160)


def small(seconds, sound, volume, side=0.25):
    i = int(seconds * RATE)
    sound = sound[:max(0, LENGTH - i)]
    for channel in (0, 1):
        bus["small"][i:i + len(sound), channel] += sound * volume * (1 + side * (channel * 2 - 1))


for scene, start in zip(story.SCENES, STARTS):
    try:
        lines = [line.split() for line in open(f"{sys.argv[1]}/{scene[0]}.txt")]
    except FileNotFoundError:
        continue
    end = 4 * scene[1] * story.BEAT
    pressed = typed = 0
    for i, (_, _, down, letters) in enumerate(lines):
        now, down, letters = story.CLIP_WAITS + i / story.FPS, int(down), int(letters)
        if now > end - 0.2:
            break
        if down != pressed:
            small(start * story.BEAT + now, blip(620, 760, 0.05) if down else blip(880, 990, 0.07), 0.055)
        if letters > typed:
            small(start * story.BEAT + now, tick(), 0.16)
        elif letters < typed:           # the line was run
            small(start * story.BEAT + now, blip(587, 587, 0.09), 0.06)
            small(start * story.BEAT + now + 0.07, blip(880, 880, 0.16), 0.06)
        pressed, typed = down, letters

# --- mixing ----------------------------------------------------------------------------

duck = np.ones(LENGTH)                  # chords make room for each kick
dip = 1 - 0.45 * np.exp(-clock(0.3) * 11)
for k in kicks:
    i = int(k * STEP * RATE)
    piece = duck[i:i + len(dip)]
    duck[i:i + len(dip)] = np.minimum(piece, dip[:len(piece)])
bus["chords"] *= duck[:, None]
bus["low"] *= 0.72 * (0.35 + 0.65 * duck)[:, None]
bus["lead"] *= 1.6                      # the melody in front
bus["small"] *= 1.5

echo = np.zeros((LENGTH, 2))            # an echo that jumps from side to side
source = bus["lead"] * 0.55 + bus["chords"] * 0.25
gap = int(3 * STEP * RATE)
for i in range(1, 5):
    echo[i * gap:] += source[:-i * gap, ::1 if i % 2 else -1] * 0.42 ** i

t = clock(1.5)                          # a room
size = 2 ** int(np.ceil(np.log2(LENGTH + len(t))))
send = bus["lead"] * 0.5 + bus["chords"] * 0.45 + bus["drums"] * 0.12 + bus["small"] * 0.5 + echo * 0.4
room = np.zeros((LENGTH, 2))
for channel in (0, 1):
    walls = filtered(rng.normal(0, 1, len(t)), 250, 5200) * np.exp(-t * 4.6)
    walls /= np.sqrt((walls ** 2).sum())
    room[:, channel] = np.fft.irfft(np.fft.rfft(send[:, channel], size) * np.fft.rfft(walls, size), size)[:LENGTH]

mix = sum(bus.values()) + echo + 0.42 * room
mix = np.tanh(mix / np.percentile(np.abs(mix), 99.9) * 0.95)
mix *= 0.62 / np.abs(mix).max()
mix[-int(0.6 * RATE):] *= np.linspace(1, 0, int(0.6 * RATE))[:, None]
with wave.open(sys.argv[2], "wb") as f:
    f.setnchannels(2)
    f.setsampwidth(2)
    f.setframerate(RATE)
    f.writeframes((mix * 32767).astype("<i2").tobytes())
if "--parts" in sys.argv:
    for name, b in bus.items():
        print("%-7s %.3f" % (name, np.sqrt((b ** 2).mean())))
print("music: %.1f seconds" % (LENGTH / RATE))
