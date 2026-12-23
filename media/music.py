"""Makes the music of the video, from nothing but arithmetic.

    python3 music.py music.wav
"""
import sys
import wave
import numpy as np
import story

RATE = 44100
rng = np.random.default_rng(7)
STARTS, BEATS = story.scene_starts()
out = np.zeros((int((BEATS * story.BEAT + 0.5) * RATE), 2))


def hz(note):
    return 440.0 * 2 ** ((note - 69) / 12)


def add(sound, beat, volume, side=0.0):
    """Mix SOUND in at BEAT; SIDE is -1 for left, 1 for right."""
    i = int(beat * story.BEAT * RATE)
    sound = sound[:max(0, len(out) - i)]
    out[i:i + len(sound), 0] += sound * volume * (1 - max(0, side) * 0.7)
    out[i:i + len(sound), 1] += sound * volume * (1 + min(0, side) * 0.7)


def clock(seconds):
    return np.arange(int(seconds * RATE)) / RATE


def fade(t, attack, release):
    return np.minimum(1, t / attack) * np.minimum(1, (t[-1] - t) / release)


def string(note, seconds=1.6):
    """A soft nylon string."""
    t = clock(seconds)
    s = sum(np.sin(2 * np.pi * hz(note) * k * t) * np.exp(-t * (2.2 + 2.4 * k)) / k ** 1.5 for k in range(1, 8))
    return s * fade(t, 0.004, 0.1)


def bars(note, seconds=2.2):
    """Wooden bars with a long soft tail, for the melody."""
    t = clock(seconds)
    f = hz(note)
    s = (np.sin(2 * np.pi * f * t) * np.exp(-t * 2.4) + 0.28 * np.sin(2 * np.pi * 4 * f * t) * np.exp(-t * 11)
         + 0.10 * np.sin(2 * np.pi * 2 * f * t) * np.exp(-t * 4))
    return s * (1 + 0.12 * np.sin(2 * np.pi * 4.5 * t)) * fade(t, 0.004, 0.1)


def bass(note, seconds):
    t = clock(seconds)
    return (np.sin(2 * np.pi * hz(note) * t) + 0.25 * np.sin(4 * np.pi * hz(note) * t)) * np.exp(-t * 1.1) * fade(t, 0.02, 0.15)


def air(notes, seconds):
    """A quiet chord that swells behind everything."""
    t = clock(seconds)
    s = sum(np.sin(2 * np.pi * hz(n) * d * t + n) for n in notes for d in (0.997, 1.003))
    return s * fade(t, seconds * 0.4, seconds * 0.45)


def brush():
    t = clock(0.09)
    s = np.convolve(rng.uniform(-1, 1, len(t)), np.ones(4) / 4, "same")
    return s * np.exp(-t * 45)


# chords as (bass, notes to pick)
C, G, Am, F, Em, Dm = ((36 + 12, [60, 64, 67, 71]), (43, [59, 62, 67, 71]), (45, [60, 64, 69, 72]),
                       (41, [60, 65, 69, 72]), (40, [59, 64, 67, 71]), (38, [62, 65, 69, 72]))
DAY, NIGHT = [C, G, Am, F], [Am, Em, F, Dm]
# melodies over 4 bars: (beat, note)
DAY_A = [(0, 76), (1.5, 79), (2, 76), (4, 74), (5.5, 71), (6, 74), (8, 72), (9.5, 76), (10, 81), (12, 79), (13.5, 77), (14, 76)]
DAY_B = [(0, 84), (1.5, 83), (2, 79), (4, 79), (5, 77), (6, 74), (8, 76), (9, 77), (10, 79), (12, 81), (14, 77)]
NIGHT_A = [(0, 76), (3, 72), (4, 71), (7, 67), (8, 69), (10, 72), (12, 74), (14, 77)]

count, before = 0, None
for bar in range(BEATS // 4):
    beat = 4 * bar
    name = story.SCENES[max(i for i, s in enumerate(STARTS) if s <= beat)][0]
    mood = {"special": "rest", "next": "rest", "future": "night", "end": "end"}.get(name, "day")
    if mood != before:
        count, before = 0, mood
    low, chord = (NIGHT if mood == "night" else DAY)[count % 4]
    if mood == "rest":
        low, chord = (F, G)[count % 2]
    if bar == BEATS // 4 - 1:
        low, chord = C
    add(air(chord[:3], 4.6 * story.BEAT), beat, 0.022)
    if bar == BEATS // 4 - 1:           # the last chord rings out
        for i, note in enumerate(chord[:3] + [72]):
            add(string(note, 2.3), beat + i * 0.12, 0.16)
        add(bass(low - 12 + 12, 2.0), beat, 0.18)
    else:
        add(bass(low, 1.1), beat, 0.20)
        if mood != "rest":
            add(bass(low + (7 if low < 45 else -5), 0.9), beat + 2.5, 0.12)
        steps = (0, 2, 1, 3, 2, 1, 2, 1) if mood in ("day", "end") else (0, None, 1, None, 2, None, 3, None)
        for i, step in enumerate(steps):
            if step is not None:
                add(string(chord[step]), beat + i * 0.5, 0.115 if i % 2 == 0 else 0.085, -0.35)
        if mood == "day" and name != "intro":
            for i in range(8):
                add(brush(), beat + i * 0.5, 0.045 if i % 4 == 2 else 0.02, 0.4)
        tune = NIGHT_A if mood == "night" else DAY_B if (count // 4) % 2 else DAY_A
        if mood != "rest":
            for at, note in tune:
                if 4 * (count % 4) <= at < 4 * (count % 4) + 4:
                    add(bars(note), beat + at % 4, 0.13, 0.25)
    count += 1

echo = np.zeros_like(out)               # a small room
for delay, much in ((0.031, 0.22), (0.047, 0.18), (0.083, 0.13), (0.127, 0.09)):
    n = int(delay * RATE)
    echo[n:] += out[:-n, ::-1] * much
mix = out + echo
mix = np.tanh(mix / np.abs(mix).max() * 1.1)
mix *= 0.5 / np.abs(mix).max()
with wave.open(sys.argv[1], "wb") as f:
    f.setnchannels(2)
    f.setsampwidth(2)
    f.setframerate(RATE)
    f.writeframes((mix * 32767).astype("<i2").tobytes())
print("music: %.1f seconds" % (len(mix) / RATE))
