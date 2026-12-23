"""Draws the MOTHFORM video. The words and the timing are in story.py.

    python3 video.py clips MOTHFORM-video.mp4 music.wav     the whole video
    python3 video.py clips still.png 312                    only frame 312
"""
import math
import os
import subprocess
import sys
from concurrent.futures import ProcessPoolExecutor
import cairo
import story

W, H = 1920, 1080
STARTS, BEATS = story.scene_starts()
PER_BEAT = story.FPS * story.BEAT
FRAMES = round(BEATS * PER_BEAT)
CUTS = [round(s * PER_BEAT) for s in STARTS] + [FRAMES]
FONT, CODE_FONT = "Baloo 2", "DejaVu Sans Mono"
TAU = 2 * math.pi
HERE = os.path.dirname(os.path.abspath(__file__))

# the colors of the program, see src/theme.lisp
INK, PAPER, BAR, WHITE = "#4a3728", "#f4ead6", "#e6d6b5", "#fdf8ec"
BODIES = {"ball": "#c8452c", "box": "#5f8296", "ring": "#e2a35c", "cone": "#8a9a4e"}
FAMILY = ["ball", "box", "ring", "cone"]

#           background  ground     words  who shows it
SETS = {
    "intro":   (PAPER, BAR, INK, None),
    "shapes":  ("#f3dfbd", "#dfbf90", INK, "ball"),
    "change":  ("#f0d9d6", "#d8aaa8", INK, "cone"),
    "turn":    ("#d3dfe2", "#9db6c0", INK, "box"),
    "robot":   ("#dfe3c8", "#b3bd86", INK, "ring"),
    "export":  ("#f3dfbd", "#dfbf90", INK, "ball"),
    "special": (INK, "#3b2b1f", PAPER, None),
    "code":    (PAPER, BAR, INK, "box"),
    "live":    (PAPER, BAR, INK, "box"),
    "yours":   (PAPER, BAR, INK, "cone"),
    "next":    ("#34495a", "#28394a", PAPER, None),
    "future":  ("#34495a", "#28394a", PAPER, None),
    "help":    (PAPER, BAR, INK, None),
    "end":     (PAPER, BAR, INK, None),
}
# how the picture moves closer: (close, middle x, middle y) at the start and later
ZOOMS = {"shapes": ((1, .5, .5), (1, .5, .5)), "change": ((1.5, .62, .33), (1.5, .62, .33)),
         "turn": ((1.35, .58, .38), (1.35, .58, .38)), "robot": ((1.15, .5, .45), (1.55, .5, .33)),
         "export": ((1.15, .5, .45), (1.5, .5, .42)), "code": ((1.45, .64, .36), (1.45, .64, .36)),
         "live": ((1, .5, .5), (1, .5, .5))}
WINDOW = (690, 118, 1160, 696)          # where the program is shown: left, top, width, height
GROUND = 912


def rgb(color, alpha=1.0):
    return tuple(int(color[i:i + 2], 16) / 255 for i in (1, 3, 5)) + (alpha,)


def between(a, b, f):
    return tuple(x + (y - x) * f for x, y in zip(rgb(a), rgb(b)))


def ease(a):
    a = min(1, max(0, a))
    return a * a * (3 - 2 * a)


def hop(a, height):
    """Lift for one jump, while A goes from 0 to 1."""
    return height * 4 * a * (1 - a) if 0 < a < 1 else 0


def round_box(c, x, y, w, h, r):
    c.new_sub_path()
    c.arc(x + w - r, y + r, r, -math.pi / 2, 0)
    c.arc(x + w - r, y + h - r, r, 0, math.pi / 2)
    c.arc(x + r, y + h - r, r, math.pi / 2, math.pi)
    c.arc(x + r, y + r, r, math.pi, math.pi * 1.5)
    c.close_path()


# --- the four shapes ----------------------------------------------------------------

def body_path(c, kind, r):
    if kind in ("ball", "ring"):
        c.new_sub_path()
        c.arc(0, 0, r, 0, TAU)
        if kind == "ring":              # its hole is its mouth
            c.new_sub_path()
            c.arc_negative(0, r * 0.28, r * 0.30, TAU, 0)
        return
    points = ([(-1, -1), (1, -1), (1, 1), (-1, 1)] if kind == "box" else [(0, -1.45), (1.12, 0.92), (-1.12, 0.92)])
    points = [(x * r * 0.93, y * r * 0.93) for x, y in points]
    corner = r * (0.26 if kind == "box" else 0.42)
    n = len(points)
    for i in range(n):
        (x0, y0), (x1, y1), (x2, y2) = points[i - 1], points[i], points[(i + 1) % n]
        a, b = math.hypot(x0 - x1, y0 - y1), math.hypot(x2 - x1, y2 - y1)
        ax, ay = x1 + (x0 - x1) * corner / a, y1 + (y0 - y1) * corner / a
        bx, by = x1 + (x2 - x1) * corner / b, y1 + (y2 - y1) * corner / b
        (c.move_to if i == 0 else c.line_to)(ax, ay)
        c.curve_to(ax + (x1 - ax) * .6, ay + (y1 - ay) * .6, bx + (x1 - bx) * .6, by + (y1 - by) * .6, bx, by)
    c.close_path()


def friend(c, kind, x, y, r, t, *, look=(0, 0), lift=0.0, line=INK):
    """Draw one of the shapes standing at (X, Y), R big. T is the time, for breathing and blinking."""
    number = FAMILY.index(kind)
    breath = 0.035 * math.sin(t * 2.1 + number * 1.7)
    c.save()
    c.translate(x, y)
    middle = -r * 1.42 - lift
    c.set_line_cap(cairo.LINE_CAP_ROUND)
    c.set_line_width(r * 0.10)
    c.set_source_rgba(*rgb(line))
    for side in (-1, 1):
        foot, up = side * r * 0.40, -lift * 0.8
        c.move_to(side * r * 0.36, middle + r * 0.6)
        c.curve_to(side * r * 0.42, middle + r * 1.0, side * r * 0.44, up - r * 0.35, foot, up - r * 0.05)
        c.stroke()
        c.save()
        c.translate(foot + side * r * 0.07, up - r * 0.05)
        c.scale(1.7, 1)
        c.arc(0, 0, r * 0.10, 0, TAU)
        c.fill()
        c.restore()
    c.translate(0, middle)
    c.scale(1 - breath * 0.6, 1 + breath)
    if kind == "ball":                  # the first of the family has moth antennae
        for side in (-1, 1):
            tip = side * r * 0.55, -r * 1.50
            c.move_to(side * r * 0.26, -r * 0.88)
            c.curve_to(side * r * 0.28, -r * 1.15, side * r * 0.36, -r * 1.38, *tip)
            c.stroke()
            c.arc(*tip, r * 0.12, 0, TAU)
            c.fill()
    c.set_source_rgba(*rgb(BODIES[kind]))
    body_path(c, kind, r)
    c.fill()
    ex, ey, er = {"ring": (.34, -.38, .16), "cone": (.27, .02, .16)}.get(kind, (.32, -.14, .17))
    blink = 0.12 if (t * 0.31 + number * 0.37) % 1 < 0.04 else 1
    lx, ly = look
    for side in (-1, 1):
        c.save()
        c.translate(side * ex * r + lx * r * 0.07, ey * r + ly * r * 0.05)
        c.scale(1, blink)
        c.set_source_rgba(*rgb(WHITE))
        c.arc(0, 0, er * r, 0, TAU)
        c.fill()
        c.set_source_rgba(*rgb(INK))
        c.arc(lx * er * r * 0.42, ly * er * r * 0.42, er * r * 0.55, 0, TAU)
        c.fill()
        c.restore()
    if kind != "ring":
        c.set_line_width(r * 0.055)
        c.set_source_rgba(*rgb(INK))
        c.arc(lx * r * 0.08, (ey + 0.26) * r, r * 0.13, math.pi * 0.18, math.pi * 0.82)
        c.stroke()
    c.restore()


# --- words ---------------------------------------------------------------------------

def set_font(c, size, bold=True, name=FONT):
    c.select_font_face(name, cairo.FONT_SLANT_NORMAL, cairo.FONT_WEIGHT_BOLD if bold else cairo.FONT_WEIGHT_NORMAL)
    c.set_font_size(size)


def words(c, text, x, y, width, size, color, bold=True, center=False, step=1.12):
    """Write TEXT in lines of at most WIDTH. Returns where the next line would be."""
    set_font(c, size, bold)
    c.set_source_rgba(*(rgb(color) if isinstance(color, str) else color))
    lines, line = [], ""
    for word in text.split():
        longer = (line + " " + word).strip()
        if line and c.text_extents(longer).x_advance > width:
            lines.append(line)
            longer = word
        line = longer
    for line in lines + [line]:
        c.move_to(x - (c.text_extents(line).x_advance / 2 if center else 0), y)
        c.show_text(line)
        y += size * step
    return y


# --- clips and pictures of the real program --------------------------------------------

class Clip:
    """Reads a clip one frame after the other, so that it never fills the memory."""

    def __init__(self, folder, name, width, height):
        self.size, self.at, self.frame = (width, height), -1, None
        self.mouse = [tuple(map(float, line.split())) for line in open(f"{folder}/{name}.txt")]
        self.pipe = subprocess.Popen(["ffmpeg", "-loglevel", "quiet", "-i", f"{folder}/{name}.mp4", "-vf",
                                      f"scale={width}:{height}", "-f", "rawvideo", "-pix_fmt", "bgra", "-"],
                                     stdout=subprocess.PIPE)

    def picture(self, i):
        i = min(max(0, i), len(self.mouse) - 1)
        w, h = self.size
        while self.at < i:
            data = self.pipe.stdout.read(w * h * 4)
            if len(data) < w * h * 4:
                break
            self.at, self.frame = self.at + 1, bytearray(data)
        return cairo.ImageSurface.create_for_data(self.frame, cairo.FORMAT_RGB24, w, h), self.mouse[i]


_clips, _pictures = {}, {}


def clip_picture(folder, name, i, width=1500, height=900):
    if name not in _clips or _clips[name].at > min(max(0, i), len(_clips[name].mouse) - 1):
        _clips[name] = Clip(folder, name, width, height)
    return _clips[name].picture(i)


def image(path):
    if path not in _pictures:
        _pictures[path] = cairo.ImageSurface.create_from_png(path)
    return _pictures[path]


def frame_box(c, x, y, w, h, r=22):
    """A window lying on the page. Whatever is drawn next stays inside it."""
    c.set_source_rgba(*rgb(INK, 0.16))
    round_box(c, x, y + 10, w, h, r)
    c.fill()
    c.set_source_rgba(*rgb(INK))
    round_box(c, x - 4, y - 4, w + 8, h + 8, r + 4)
    c.fill()
    round_box(c, x, y, w, h, r)
    c.clip()


def show_program(c, folder, name, frame, at):
    x, y, w, h = WINDOW
    picture, (mx, my, down) = clip_picture(folder, name, frame - 12)
    pw, ph = picture.get_width(), picture.get_height()
    first, later = ZOOMS[name]
    f = ease((at - 5) / 3)
    close, px, py = (a + (b - a) * f for a, b in zip(first, later))
    c.save()
    frame_box(c, x, y, w, h)
    c.translate(x, y)
    c.scale(w / pw * close, h / ph * close)
    c.translate(-min(pw - pw / close, max(0, pw * px - pw / close / 2)), -min(ph - ph / close, max(0, ph * py - ph / close / 2)))
    c.set_source_surface(picture)
    c.paint()
    if name != "live":
        c.translate(mx * pw, my * ph)
        if down:
            c.set_source_rgba(*rgb(BODIES["ball"], 0.28))
            c.arc(0, 0, 30, 0, TAU)
            c.fill()
        c.scale(0.95, 0.95)
        c.move_to(0, 0)
        for ax, ay in ((0, 46), (11, 36), (20, 55), (29, 51), (20, 33), (35, 32)):
            c.line_to(ax, ay)
        c.close_path()
        c.set_line_join(cairo.LINE_JOIN_ROUND)
        c.set_source_rgba(*rgb(INK))
        c.set_line_width(7)
        c.stroke_preserve()
        c.set_source_rgba(*rgb(WHITE))
        c.fill()
    c.restore()


# --- the scenes: AT is the beat in the scene, FRAME the frame in the scene ------------------

def with_program(c, folder, name, frame, at, t):
    show_program(c, folder, name, frame, at)
    if name == "live":
        x, y = WINDOW[0] + 34, WINDOW[1] + WINDOW[3] - 172
        c.set_source_rgba(*rgb("#33261b"))
        round_box(c, x, y, WINDOW[2] - 68, 140, 16)
        c.fill()
        set_font(c, 27, False, CODE_FONT)
        for row, (first, last, text) in enumerate(story.TYPED):
            shown = int(len(text) * min(1, max(0, (frame - 12 - first) / (last - first))))
            if frame - 12 >= first - 10:
                c.set_source_rgba(*rgb("#e2a35c"))
                c.move_to(x + 28, y + 56 + 48 * row)
                c.show_text("> ")
                c.set_source_rgba(*rgb(PAPER))
                c.show_text(text[:shown] + ("_" if shown < len(text) else ""))


def yours(c, folder, frame, at):
    x, y, w, h = WINDOW
    c.save()
    frame_box(c, x, y, w, h)
    c.set_source_rgba(*rgb(PAPER))
    c.paint()
    picture = image(f"{HERE}/pictures/exported.png")
    c.save()
    c.rectangle(x + w * 0.63, y, w * 0.37, h)
    c.clip()
    size = 1.12
    c.translate(x + w * 0.815 - picture.get_width() * size / 2, y + h * 0.60 - picture.get_height() * size * 0.42)
    c.scale(size, size)
    c.set_source_surface(picture)
    c.paint()
    c.restore()
    set_font(c, 20, False, CODE_FONT)
    c.set_source_rgba(*rgb(INK, 0.6))
    c.move_to(x + 36, y + 52)
    c.show_text("wizard.moth")
    lines = [line.rstrip() for line in open(f"{HERE}/../examples/1-wizard.moth")][2:22]
    for i, line in enumerate(lines):
        a = ease(at * 1.6 - i * 0.16)
        if len(line) > 62:
            line = line[:59] + "..."
        c.set_source_rgba(*rgb(BODIES["ball"] if line.startswith(";") else INK, a))
        c.move_to(x + 36, y + 100 + 29.5 * i)
        c.show_text(line)
    c.restore()


def future(c, folder, frame, at):
    head, text = next(s[2:] for s in story.SCENES if s[0] == "future")
    words(c, head, W / 2, 170, 1700, 74, PAPER, center=True)
    for i, (name, label) in enumerate(story.FUTURE):
        start = round((1.5 + 5 * i) * PER_BEAT)
        a = ease((frame - start) / 18)
        if a <= 0:
            continue
        w, h = 560, 400
        x, y = 60 + 620 * i, 270 + 24 * (1 - a)
        picture, _ = clip_picture(folder, name, frame - start - 8, 720, 432)
        c.push_group()
        c.save()
        frame_box(c, x, y, w, h)
        c.set_source_surface(picture, x - (720 - w) / 2, y - (432 - h) / 2)
        c.paint()
        c.restore()
        words(c, label, x + w / 2, y + h + 72, w, 46, PAPER, center=True)
        c.pop_group_to_source()
        c.paint_with_alpha(a)
    words(c, text, W / 2, 985, 1700, 42, rgb(PAPER, ease((at - 14) / 1.5)), bold=False, center=True)


def ask(c, at, t):
    x = 960
    head, text = next(s[2:] for s in story.SCENES if s[0] == "help")
    y = words(c, head, x, 260, 900, 80, INK)
    y = words(c, text, x, y + 14, 880, 46, INK, bold=False) + 26
    for i, question in enumerate(story.QUESTIONS):
        a = ease((at - 2.5 - 1.8 * i) / 1.2)
        c.set_source_rgba(*rgb(WHITE, a))
        round_box(c, x, y + 112 * i, 760, 90, 20)
        c.fill()
        words(c, question, x + 36, y + 59 + 112 * i, 700, 44, rgb(INK, a))
    for i, kind in enumerate(FAMILY):
        friend(c, kind, 180 + 195 * i, GROUND + 40, 82, t, look=(0.9, -0.3), lift=hop((at - 0.4 - 0.35 * i) / 0.9, 40))


def cover(c, folder, name, at, t):
    head, text = next(s[2:] for s in story.SCENES if s[0] == name)
    a = ease(at / 1.5)
    if name == "end":
        icon = image(f"{folder}/icon.png")
        size = 250 / icon.get_width()
        c.save()
        c.translate(W / 2 - 125, 90)
        c.scale(size, size)
        c.set_source_surface(icon)
        c.paint()
        c.restore()
    top = 490 if name == "end" else 370
    words(c, head, W / 2, top, 1800, 200 if name == "intro" else 150, rgb(INK, a), center=True)
    words(c, text, W / 2, top + 95, 1700, 56, rgb(INK, ease((at - 1.5) / 1.5)), bold=False, center=True)
    if name == "end":
        words(c, story.CREDITS, W / 2, 1035, 1800, 32, rgb(INK, ease((at - 3) / 1.5)), bold=False, center=True)
    for i, kind in enumerate(FAMILY):
        b = (at - 0.6 - 0.9 * i) / 1.0 if name == "intro" else 2
        if b > 0:                       # they come up from behind the ground, one by one
            r = 92
            c.save()
            c.rectangle(0, 0, W, GROUND + 26)
            c.clip()
            friend(c, kind, 585 + 250 * i, GROUND + 24 + 330 * (1 - ease(b)), r, t, look=(0, -0.2))
            c.restore()


def scenery(c, back, ground):
    c.set_source_rgba(*back)
    c.paint()
    c.set_source_rgba(*ground)
    c.move_to(0, GROUND + 6)
    c.curve_to(W * 0.3, GROUND - 26, W * 0.65, GROUND + 26, W, GROUND - 8)
    c.line_to(W, H)
    c.line_to(0, H)
    c.close_path()
    c.fill()


def draw(folder, frame):
    k = max(i for i, cut in enumerate(CUTS[:-1]) if cut <= frame)
    name, _, head, text = story.SCENES[k]
    inside, left_over, t = frame - CUTS[k], CUTS[k + 1] - frame, frame / story.FPS
    at = inside / PER_BEAT
    back, ground, color, host = SETS[name]
    old = SETS[story.SCENES[k - 1][0]] if k else SETS[name]
    surface = cairo.ImageSurface(cairo.FORMAT_RGB24, W, H)
    c = cairo.Context(surface)
    f = ease(inside / 14)               # the colors change slowly, nothing jumps
    scenery(c, between(old[0], back, f), between(old[1], ground, f))
    c.push_group()
    if name in ("intro", "end"):
        cover(c, folder, name, at, t)
    elif name in ("special", "next"):
        words(c, head, W / 2, 560, 1700, 130, color, center=True)
    elif name == "future":
        future(c, folder, inside, at)
    elif name == "help":
        ask(c, at, t)
    else:
        if name == "yours":
            yours(c, folder, inside, at)
        else:
            with_program(c, folder, name, inside, at, t)
        y = words(c, head, 80, 190, 560, 78, color, step=1.0)
        words(c, text, 80, y + 12, 540, 43, color, bold=False)
        friend(c, host, 235, GROUND + 60, 96, t, look=(0.9, -0.35), lift=hop((at - 0.5) / 0.9, 34))
    c.pop_group_to_source()
    show = 1 if k == 0 else ease((inside - 5) / 12)
    c.paint_with_alpha(min(show, ease(left_over / 9)))
    surface.flush()
    return surface


def part(job):
    folder, first, last, path = job
    ffmpeg = subprocess.Popen(["ffmpeg", "-loglevel", "error", "-y", "-f", "rawvideo", "-pix_fmt", "bgra", "-s", f"{W}x{H}",
                               "-r", str(story.FPS), "-i", "-", "-vf", "scale=out_color_matrix=bt709:out_range=tv",
                               "-c:v", "libx264", "-crf", "18", "-preset", "medium", "-threads", "2", "-pix_fmt", "yuv420p",
                               "-colorspace", "bt709", "-color_primaries", "bt709", "-color_trc", "bt709", path],
                              stdin=subprocess.PIPE)
    for frame in range(first, last):
        ffmpeg.stdin.write(draw(folder, frame).get_data())
    ffmpeg.stdin.close()
    if ffmpeg.wait():
        raise RuntimeError("ffmpeg failed")
    return path


def main():
    folder, target, extra = sys.argv[1:4]
    if target.endswith(".png"):
        draw(folder, int(extra)).write_to_png(target)
        return
    jobs = [(folder, a, b, os.path.join(folder, f"part-{i:02}.mp4")) for i, (a, b) in enumerate(zip(CUTS, CUTS[1:]))]
    with ProcessPoolExecutor(max(1, min(6, (os.cpu_count() or 2) // 2))) as pool:
        parts = list(pool.map(part, jobs))
    with open(os.path.join(folder, "parts.txt"), "w") as f:
        f.writelines(f"file '{os.path.basename(p)}'\n" for p in parts)
    subprocess.run(["ffmpeg", "-loglevel", "error", "-y", "-f", "concat", "-i", os.path.join(folder, "parts.txt"), "-i", extra,
                    "-c:v", "copy", "-c:a", "aac", "-b:a", "192k", "-t", str(FRAMES / story.FPS),
                    "-movflags", "+faststart", target], check=True)
    print(f"video: {FRAMES / story.FPS:.0f} seconds")


if __name__ == "__main__":
    main()
