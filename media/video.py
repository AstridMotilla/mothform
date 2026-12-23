"""Draws the MOTHFORM video. The words and the timing are in story.py.

    python3 video.py clips MOTHFORM-video.mp4 music.wav     the whole video
    python3 video.py clips still.png 312                    only frame 312

Every movement is a function of the time in seconds, so any frame can be drawn alone.
"""
import ctypes
import math
import os
import subprocess
import sys
from concurrent.futures import ProcessPoolExecutor
import cairo
from fontTools.ttLib import TTFont
from fontTools.varLib import instancer
import story

W, H = 1920, 1080
STARTS, BEATS = story.scene_starts()
FPS = story.FPS
FRAMES = round(BEATS * story.BEAT * FPS)
CUTS = [round(s * story.BEAT * FPS) for s in STARTS] + [FRAMES]
NAMES = [s[0] for s in story.SCENES]
TEXT_FONT, TITLE_FONT, CODE_FONT = "MOTHFORM text", "MOTHFORM title", "DejaVu Sans Mono"
TAU = 2 * math.pi
HERE = os.path.dirname(os.path.abspath(__file__))


def cut_fonts():
    """Baloo 2 has an adjustable weight, and its letters get small notches when it is drawn
    like that. So the two weights used here are cut into fonts of their own."""
    fontconfig = ctypes.CDLL("libfontconfig.so.1")
    fontconfig.FcConfigAppFontAddFile.argtypes = [ctypes.c_void_p, ctypes.c_char_p]
    os.makedirs(f"{HERE}/clips", exist_ok=True)
    for family, weight in ((TEXT_FONT, 450), (TITLE_FONT, 700)):
        path = f"{HERE}/clips/{family.split()[1]}-video.ttf"
        if not os.path.exists(path):
            found = subprocess.run(["fc-list", "Baloo 2", "file"], capture_output=True, text=True).stdout.split(":")[0]
            if not found:
                sys.exit("Please install the font Baloo 2")
            font = instancer.instantiateVariableFont(TTFont(found), {"wght": weight})
            for record in font["name"].names:
                if record.nameID in (1, 4, 6, 16):
                    record.string = family.replace(" ", "-") if record.nameID == 6 else family
                elif record.nameID in (2, 17):
                    record.string = "Regular"
            font["OS/2"].usWeightClass = 400
            font.save(path)
        fontconfig.FcConfigAppFontAddFile(None, path.encode())


cut_fonts()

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
         "live": ((1.18, .53, .56), (1.18, .53, .56)), "yours": ((1.18, .53, .56), (1.18, .53, .56))}
WINDOW = (690, 118, 1160, 696)          # where the program is shown: left, top, width, height
GROUND = 912
HOST = (235, GROUND + 60, 96)           # where the one who shows it stands, and how big


def rgb(color, alpha=1.0):
    return tuple(int(color[i:i + 2], 16) / 255 for i in (1, 3, 5)) + (alpha,)


def between(a, b, f):
    return tuple(x + (y - x) * f for x, y in zip(rgb(a), rgb(b)))


# --- how things move ----------------------------------------------------------------

def part_of(s, start, seconds):
    return min(1, max(0, (s - start) / seconds))


def ease(a):
    """Starts and stops gently."""
    a = min(1, max(0, a))
    return a * a * a * (10 + a * (6 * a - 15))


def arrive(a):
    """Comes fast and settles slowly."""
    a = min(1, max(0, a))
    return 1 - (1 - a) ** 4


def settle(a):
    """Like ARRIVE, but goes a little too far first."""
    a = min(1, max(0, a)) - 1
    return 1 + 2.1 * a ** 3 + 1.1 * a ** 2


def lerp(a, b, f):
    return a + (b - a) * f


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


def eyelids(t, number):
    """1 is open, 0 is closed. Everyone blinks in their own rhythm, sometimes twice."""
    rhythm = 3.1 + 0.67 * number
    a = (t + number * 1.3) % rhythm
    again = int((t + number * 1.3) / rhythm) % 3 == number % 3
    for start in (0.0, 0.28) if again else (0.0,):
        if start <= a < start + 0.17:
            return max(0.08, abs((a - start) / 0.085 - 1))
    return 1


def friend(c, kind, x, y, r, t, *, look=(0, 0), lift=0.0, line=INK, walk=0.0, stride=0.0, squash=0.0, shadow=0.16):
    """Draw one of the shapes standing at (X, Y), R big, at the time T.
    WALK is how far it has walked, STRIDE how big its steps are (0 to 1),
    and SQUASH presses it flat (above 0) or stretches it (below 0)."""
    number = FAMILY.index(kind)
    breath = 0.018 * math.sin(t * 2.1 + number * 1.7)
    phase = walk / (r * 0.42)
    bob = stride * r * 0.07 * abs(math.sin(phase))
    tall, wide = 1 + breath - squash, 1 - breath * 0.6 + squash * 0.75
    c.save()
    c.translate(x, y)
    if shadow:
        near = 1 / (1 + max(0, lift) / (r * 1.1))
        c.save()
        c.scale(1, 0.17)
        glow = cairo.RadialGradient(0, 0, 0, 0, 0, r * 1.15 * (0.6 + 0.4 * near))
        for stop, much in ((0, 1), (0.55, 0.75), (1, 0)):
            glow.add_color_stop_rgba(stop, *rgb(INK, shadow * 1.5 * near * much))
        c.set_source(glow)
        c.arc(0, 0, r * 1.2, 0, TAU)
        c.fill()
        c.restore()
    leg = r * 0.62 * (1 - squash * 0.9)
    middle = -leg - r * 0.80 * tall - lift - bob
    c.set_line_cap(cairo.LINE_CAP_ROUND)
    c.set_line_width(r * 0.10)
    c.set_source_rgba(*rgb(line))
    for side in (-1, 1):
        turn = phase + (math.pi if side > 0 else 0)
        foot = side * r * 0.40 + stride * r * 0.30 * math.cos(turn)
        up = -lift * 0.86 - stride * r * 0.20 * max(0, -math.sin(turn))
        hip = middle + r * 0.62 * tall
        c.move_to(side * r * 0.36, hip)
        c.curve_to(side * r * 0.42, hip + (up - hip) * 0.45, foot - r * 0.02, up - r * 0.35, foot, up - r * 0.06)
        c.stroke()
        c.save()
        c.translate(foot + (look[0] or side) * r * 0.05, up - r * 0.065)
        c.scale(1.7, 1)
        c.arc(0, 0, r * 0.10, 0, TAU)
        c.fill()
        c.restore()
    c.translate(0, middle)
    c.rotate(stride * 0.05 * math.sin(phase) + stride * 0.05 * (look[0] > 0) - stride * 0.05 * (look[0] < 0))
    c.scale(wide, tall)
    if kind == "ball":                  # the first of the family has moth antennae
        sway = 0.05 * math.sin(t * 1.7) + 0.10 * stride * math.sin(phase * 2 - 0.8) + squash * 0.5
        for side in (-1, 1):
            tip = side * r * (0.55 + sway * side * 0.6 + abs(squash) * 0.3), -r * (1.50 - squash * 0.4)
            c.move_to(side * r * 0.26, -r * 0.88)
            c.curve_to(side * r * 0.28, -r * 1.15, side * r * 0.36, -r * 1.38, *tip)
            c.stroke()
            c.arc(*tip, r * 0.12, 0, TAU)
            c.fill()
    c.save()                            # the body, with light from the upper left
    c.set_source_rgba(*rgb(BODIES[kind]))
    body_path(c, kind, r)
    c.fill_preserve()
    c.clip()
    for (gx, gy, gr), color, much in (((-0.45, -0.75, 1.5), WHITE, 0.26), ((0.55, 1.35, 1.35), INK, 0.24)):
        light = cairo.RadialGradient(gx * r, gy * r, 0, gx * r, gy * r, gr * r)
        light.add_color_stop_rgba(0, *rgb(color, much))
        light.add_color_stop_rgba(1, *rgb(color, 0))
        c.set_source(light)
        c.paint()
    c.restore()
    ex, ey, er = {"ring": (.34, -.38, .16), "cone": (.27, .02, .16)}.get(kind, (.32, -.14, .17))
    lids = eyelids(t, number)
    lx, ly = look
    for side in (-1, 1):
        c.save()
        c.translate(side * ex * r + lx * r * 0.09, ey * r + ly * r * 0.06)
        c.scale(1, lids)
        c.set_source_rgba(*rgb(WHITE))
        c.arc(0, 0, er * r, 0, TAU)
        c.fill()
        c.set_source_rgba(*rgb(INK))
        c.arc(lx * er * r * 0.42, ly * er * r * 0.42, er * r * 0.55, 0, TAU)
        c.fill()
        c.set_source_rgba(*rgb(WHITE))
        c.arc(lx * er * r * 0.42 - er * r * 0.18, ly * er * r * 0.42 - er * r * 0.20, er * r * 0.15, 0, TAU)
        c.fill()
        c.restore()
    if kind != "ring":
        c.set_line_width(r * 0.055)
        c.set_source_rgba(*rgb(INK))
        c.arc(lx * r * 0.10, (ey + 0.26) * r, r * 0.13, math.pi * 0.18, math.pi * 0.82)
        c.stroke()
    c.restore()


def walker(c, kind, x0, x1, start, seconds, s, t, y, r, look, r0=None, y0=None):
    """A friend who walks from X0 to X1, and looks at LOOK before and after."""
    a = part_of(s, start, seconds)
    f = ease(a)
    x, way = lerp(x0, x1, f), 1 if x1 > x0 else -1
    moving = min(1, 5 * a, 5 * (1 - a)) if 0 < a < 1 else 0
    friend(c, kind, x, lerp(y if y0 is None else y0, y, f), lerp(r if r0 is None else r0, r, f), t,
           look=(lerp(look[0], way * 0.9, moving), lerp(look[1], 0, moving)), walk=(x - x0) * way, stride=moving)


def landing(s, height=700.0, fall=0.42):
    """(lift, squash) of somebody who falls onto the ground from HEIGHT."""
    if s < fall:
        return height * (1 - (s / fall) ** 2), -0.16 * s / fall
    s -= fall
    return 0.0, 0.26 * math.exp(-7.5 * s) * math.cos(19 * s)


# --- words ---------------------------------------------------------------------------

def set_font(c, size, bold=True, name=None):
    options = cairo.FontOptions()       # letters may stand between two pixels, or they would shake
    options.set_hint_style(cairo.HINT_STYLE_NONE)
    options.set_hint_metrics(cairo.HINT_METRICS_OFF)
    options.set_antialias(cairo.ANTIALIAS_GRAY)
    c.set_font_options(options)
    c.select_font_face(name or (TITLE_FONT if bold else TEXT_FONT))
    c.set_font_size(size)


def words(c, text, x, y, width, size, color, s=9, left=9, delay=0.0, bold=True, center=False, step=1.12, letters=False):
    """Write TEXT in lines of at most WIDTH; its words rise one after the other when S seconds
    have passed, and leave when there are only LEFT seconds. Returns where the next line would be."""
    set_font(c, size, bold)
    lines, line = [], ""
    for word in text.split():
        longer = (line + " " + word).strip()
        if line and c.text_extents(longer).x_advance > width:
            lines.append(line)
            longer = word
        line = longer
    count, gone = 0, ease(1 - left / 0.32)
    for line in lines + [line]:
        x0 = x - (c.text_extents(line).x_advance / 2 if center else 0)
        at = 0
        for piece in list(line) if letters else line.split(" "):
            a = part_of(s, delay + count * (0.045 if letters else 0.055), 0.6)
            if a > 0 and piece.strip() and gone < 1:
                before = c.text_extents(line[:at]).x_advance
                rise = (1 - (settle(a) if letters else arrive(a))) * size * (0.8 if letters else 0.45)
                c.set_source_rgba(*rgb(color, ease(a * 1.8) * (1 - gone)))
                c.move_to(x0 + before, y + rise - gone * 14)
                c.show_text(piece)
            at += len(piece) + (0 if letters else 1)
            count += 1
        y += size * step
    return y


# --- clips and pictures of the real program --------------------------------------------

class Clip:
    """Reads a clip one frame after the other, so that it never fills the memory."""

    def __init__(self, folder, name, width, height):
        self.size, self.at, self.frame = (width, height), -1, None
        self.mouse = [tuple(map(float, line.split()))[:3] for line in open(f"{folder}/{name}.txt")]
        self.pipe = subprocess.Popen(["ffmpeg", "-loglevel", "quiet", "-i", f"{folder}/{name}.mp4", "-vf",
                                      f"scale={width}:{height}:flags=lanczos", "-f", "rawvideo", "-pix_fmt", "bgra", "-"],
                                     stdout=subprocess.PIPE)

    def picture(self, i):
        i = min(max(0, i), len(self.mouse) - 1)
        w, h = self.size
        while self.at < i:
            data = self.pipe.stdout.read(w * h * 4)
            if len(data) < w * h * 4:
                break
            self.at, self.frame = self.at + 1, bytearray(data)
        return cairo.ImageSurface.create_for_data(self.frame, cairo.FORMAT_RGB24, w, h)


_clips, _pictures = {}, {}


def clip_frame(s):
    return round((s - story.CLIP_WAITS) * FPS)


def clip(folder, name, i=0, width=1740, height=1044):
    """The clip, ready to give its frame I."""
    if name not in _clips or _clips[name].at > min(max(0, i), len(_clips[name].mouse) - 1):
        _clips[name] = Clip(folder, name, width, height)
    return _clips[name]


def image(path):
    if path not in _pictures:
        _pictures[path] = cairo.ImageSurface.create_from_png(path)
    return _pictures[path]


def frame_box(c, x, y, w, h, r=22):
    """A window lying on the page. Whatever is drawn next stays inside it."""
    for i in range(9):                  # a soft shadow
        c.set_source_rgba(*rgb(INK, 0.022))
        round_box(c, x - 14 + 3 * i, y + 2 + 3 * i, w + 28 - 6 * i, h + 34 - 6 * i, r + 14 - i)
        c.fill()
    c.set_source_rgba(*rgb(INK))
    round_box(c, x - 4, y - 4, w + 8, h + 8, r + 4)
    c.fill()
    round_box(c, x, y, w, h, r)
    c.clip()


def view(name, s):
    first, later = ZOOMS[name]
    f = ease((s - 2.4) / 1.9)
    return tuple(lerp(a, b, f) for a, b in zip(first, later))


def placed(at, close, px, py):
    """Where a point of the program (0 to 1) is inside the window, seen through a view."""
    def one(p, middle):
        return (p - min(1 - 1 / close, max(0, middle - 1 / close / 2))) * close
    return one(at[0], px), one(at[1], py)


def program(c, folder, name, s, seen):
    """What the program shows, drawn into the unit of the window."""
    x, y, w, h = WINDOW
    i = clip_frame(s)
    film = clip(folder, name, i)
    picture = film.picture(i)
    close, px, py = seen
    left, top = placed((0, 0), *seen)
    c.save()
    c.translate(x + left * w, y + top * h)
    c.scale(w / picture.get_width() * close, h / picture.get_height() * close)
    c.set_source_surface(picture)
    c.get_source().set_filter(cairo.FILTER_BEST if close < 1.3 else cairo.FILTER_GOOD)
    c.paint()
    c.restore()
    if name == "live":
        return
    i = min(max(0, i), len(film.mouse) - 1)
    mx, my, down = film.mouse[i]
    ax, ay = placed((mx, my), *seen)
    c.save()
    c.translate(x + ax * w, y + ay * h)
    since = next((n for n in range(30) if i - n > 0 and film.mouse[i - n][2] and not film.mouse[i - n - 1][2]), None)
    if since is not None:               # a ring that opens where the button was pressed
        a = since / 30
        c.set_source_rgba(*rgb(BODIES["ball"], 0.55 * (1 - a) ** 1.5))
        c.set_line_width(5 * (1 - a) + 1)
        c.arc(0, 0, 10 + 34 * arrive(a), 0, TAU)
        c.stroke()
    size = 0.92 if down else 1.0
    c.scale(size, size)
    for dx, dy, color, line in ((3, 5, rgb(INK, 0.18), 7), (0, 0, None, 7)):
        c.save()
        c.translate(dx, dy)
        c.move_to(0, 0)
        for qx, qy in ((0, 46), (11, 36), (20, 55), (29, 51), (20, 33), (35, 32)):
            c.line_to(qx, qy)
        c.close_path()
        c.set_line_join(cairo.LINE_JOIN_ROUND)
        c.set_line_width(line)
        c.set_source_rgba(*(color or rgb(INK)))
        c.stroke_preserve()
        if color is None:
            c.set_source_rgba(*rgb(WHITE))
        c.fill()
        c.restore()
    c.restore()


def page(c, s):
    """The scene "yours": a scene file, and what it makes."""
    x, y, w, h = WINDOW
    c.set_source_rgba(*rgb(PAPER))
    c.paint()
    picture = image(f"{HERE}/pictures/exported.png")
    a = part_of(s, 0.5, 0.9)
    c.save()
    c.rectangle(x + w * 0.63, y, w * 0.37, h)
    c.clip()
    size = 1.12
    c.translate(x + w * 0.815 - picture.get_width() * size / 2,
                y + h * 0.60 - picture.get_height() * size * 0.42 + 50 * (1 - arrive(a)))
    c.scale(size, size)
    c.set_source_surface(picture)
    c.paint_with_alpha(ease(a * 1.6))
    c.restore()
    set_font(c, 20, False, CODE_FONT)
    c.set_source_rgba(*rgb(INK, 0.6))
    c.move_to(x + 36, y + 52)
    c.show_text("wizard.moth")
    lines = [line.rstrip() for line in open(f"{HERE}/../examples/1-wizard.moth")][2:22]
    for i, line in enumerate(lines):
        a = part_of(s, 0.35 + i * 0.07, 0.5)
        if len(line) > 62:
            line = line[:59] + "..."
        c.set_source_rgba(*rgb(BODIES["ball"] if line.startswith(";") else INK, ease(a * 1.5)))
        c.move_to(x + 36 + 24 * (1 - arrive(a)), y + 100 + 29.5 * i)
        c.show_text(line)


# --- the scenes: S is the time in the scene, LEFT what is left of it, T the time in the video ------

def length(k):
    return (CUTS[k + 1] - CUTS[k]) / FPS


def windowed(k):
    return 0 <= k < len(NAMES) and SETS[NAMES[k]][3] is not None


def with_window(c, folder, k, s, left, t):
    """The window stays where it is from one scene to the next, and only what it shows changes."""
    name, _, head, text = story.SCENES[k]
    new, last = not windowed(k - 1), not windowed(k + 1)
    late = s - (0.45 if new and dark(NAMES[k - 1]) else 0) # after the night, wait for the day
    seen = view(name, s)
    if not new:                         # go on from where the last scene was looking
        before = view(NAMES[k - 1], length(k - 1))
        f = ease(s / 0.9)
        seen = tuple(lerp(a, b, f) for a, b in zip(before, seen))
    dy, alpha = 0, 1
    if new:
        dy, alpha = 110 * (1 - settle(part_of(late, 0.1, 0.8))), ease(part_of(late, 0.1, 0.35))
    if last:
        gone = ease(1 - left / 0.42)
        dy, alpha = dy + 70 * gone, alpha * (1 - gone)
    if alpha > 0:
        c.push_group()
        c.save()
        c.translate(0, dy)
        frame_box(c, *WINDOW)
        mix = 1 if new else ease(s / 0.45)
        if mix < 1:
            program(c, folder, NAMES[k - 1], length(k - 1) + s, seen)
            c.push_group()
        if name == "yours":
            page(c, s)
        else:
            program(c, folder, name, s, seen)
        if mix < 1:
            c.pop_group_to_source()
            c.paint_with_alpha(mix)
        c.restore()
        c.pop_group_to_source()
        c.paint_with_alpha(alpha)
    y = words(c, head, 80, 190, 560, 78, SETS[name][2], late, left, 0.15, step=1.0)
    words(c, text, 80, y + 12, 540, 43, SETS[name][2], late, left, 0.4, bold=False)

    host = SETS[name][3]                # the host looks at what the mouse does
    x, y, r = HOST
    look = (0.9, -0.35)
    if name not in ("live", "yours"):
        film = clip(folder, name, clip_frame(s))
        mouse = film.mouse[min(max(0, clip_frame(s)), len(film.mouse) - 1)]
        px, py = placed(mouse[:2], *seen)
        dx, dy = WINDOW[0] + px * WINDOW[2] - x, WINDOW[1] + py * WINDOW[3] - (y - 1.4 * r)
        look = (dx / math.hypot(dx, dy), max(-1, 1.3 * dy / math.hypot(dx, dy)))
    leaves = last or SETS[NAMES[k + 1]][3] != host
    if leaves and left < 0.95:
        walker(c, host, x, -170, 0, 0.95, 0.95 - left, t, y, r, look)
    elif NAMES[k - 1] == "intro":       # the ball comes from the first scene
        walker(c, host, 585, x, 0, 1.1, s, t, y, r, look, 92, GROUND + 24)
    elif new or SETS[NAMES[k - 1]][3] != host:
        walker(c, host, -170, x, 0.05, 0.95, late, t, y, r, look)
    else:
        friend(c, host, x, y, r, t, look=look)


def future(c, folder, s, left):
    head, text = next(q[2:] for q in story.SCENES if q[0] == "future")
    words(c, head, W / 2, 170, 1700, 74, PAPER, s, left, 0.1, center=True)
    for i, (name, label) in enumerate(story.FUTURE):
        start = 0.9 + 3.0 * i
        a = part_of(s, start, 0.8)
        alpha = ease(a * 2) * (1 - ease(1 - (left - 0.06 * i) / 0.4))
        if a <= 0 or alpha <= 0:
            continue
        w, h = 560, 400
        x, y = 60 + 620 * i, 270 + 90 * (1 - settle(a))
        n = round((s - start - 0.3) * FPS)
        picture = clip(folder, name, n, 1440, 864).picture(n)
        c.push_group()
        c.save()
        frame_box(c, x, y, w, h)
        c.translate(x - (720 - w) / 2, y - (432 - h) / 2)
        c.scale(0.5, 0.5)
        c.set_source_surface(picture)
        c.get_source().set_filter(cairo.FILTER_BEST)
        c.paint()
        c.restore()
        c.pop_group_to_source()
        c.paint_with_alpha(alpha)
        words(c, label, 60 + 620 * i + w / 2, 270 + h + 72, w, 46, PAPER, s, left, start + 0.25, center=True)
    words(c, text, W / 2, 985, 1700, 42, PAPER, s, left, 9.0, bold=False, center=True)


HELPERS = [(180 + 195 * i, GROUND + 40, 82) for i in range(4)]
ROW = [(585 + 250 * i, GROUND + 24, 92) for i in range(4)]


def ask(c, s, left, t):
    head, text = next(q[2:] for q in story.SCENES if q[0] == "help")
    x = 960
    y = words(c, head, x, 260, 900, 80, INK, s, left, 0.65)
    y = words(c, text, x, y + 14, 880, 46, INK, s, left, 0.95, bold=False) + 26
    look = (0.9, -0.3)
    for i, question in enumerate(story.QUESTIONS):
        start = 1.5 + 1.1 * i
        a = part_of(s, start, 0.7)
        gone = ease(1 - (left - 0.05 * (2 - i)) / 0.35)
        if a > 0 and gone < 1:
            c.push_group()
            c.set_source_rgba(*rgb(INK, 0.10))
            round_box(c, x, y + 112 * i + 5, 760, 90, 20)
            c.fill()
            c.set_source_rgba(*rgb(WHITE))
            round_box(c, x, y + 112 * i, 760, 90, 20)
            c.fill()
            words(c, question, x + 36, y + 59 + 112 * i, 700, 44, INK)
            c.pop_group_to_source()
            pattern = c.get_source()
            pattern.set_matrix(cairo.Matrix(x0=-80 * (1 - settle(a))))
            c.paint_with_alpha(ease(a * 2) * (1 - gone))
            look = (0.9, -0.35 + 0.22 * i)
    for i, kind in reversed(list(enumerate(FAMILY))):
        fx, fy, r = HELPERS[i]
        walker(c, kind, fx - 950, fx, 0.45 + 0.13 * (3 - i), 1.5, s, t, fy, r, look)


def cover(c, folder, name, s, left, t):
    head, text = next(q[2:] for q in story.SCENES if q[0] == name)
    if name == "end":
        icon = image(f"{folder}/icon.png")
        a = part_of(s, 0.25, 0.8)
        size = 250 / icon.get_width() * max(0.01, settle(a))
        c.save()
        c.translate(W / 2, 215)
        c.scale(size, size)
        c.translate(-icon.get_width() / 2, -icon.get_height() / 2)
        c.set_source_surface(icon)
        c.get_source().set_filter(cairo.FILTER_BEST)
        c.paint_with_alpha(ease(a * 2))
        c.restore()
        words(c, head, W / 2, 490, 1800, 150, INK, s, 9, 0.5, center=True, letters=True)
        words(c, text, W / 2, 585, 1700, 56, INK, s, 9, 1.3, bold=False, center=True)
        words(c, story.CREDITS, W / 2, 1035, 1800, 32, INK, s, 9, 2.2, bold=False, center=True)
        for i, kind in enumerate(FAMILY):
            (x0, y0, r0), (x1, y1, r1) = HELPERS[i], ROW[i]
            walker(c, kind, x0, x1, 0.1 * (3 - i), 1.5, s, t, y1, r1, (0, -0.25), r0, y0)
        return
    words(c, head, W / 2, 370, 1800, 200, INK, s, left, 0.25, center=True, letters=True)
    words(c, text, W / 2, 465, 1700, 56, INK, s, left, 1.1, bold=False, center=True)
    for i, kind in enumerate(FAMILY):   # they fall in on the beat, one by one
        since = s - (1 + i) * 2 * story.BEAT + 0.42
        if since < 0:
            continue
        lift, squash = landing(since)
        x, y, r = ROW[i]
        away = 0.85 - left - 0.09 * (3 - i)
        if i and away > 0:              # and the ball goes on alone to the next scene
            lift, squash = 620 * away - 2600 * away ** 2, -0.1
        look = (0.7 * math.sin(max(0, s - 3.4) * 1.5), -0.25)
        friend(c, kind, x, y, r, t, look=look if left > 0.5 else (-0.8, -0.1), lift=lift, squash=squash,
               shadow=0.16 if lift >= 0 else 0)


def scenery(c, back, ground, top=None):
    """The paper and the ground. With TOP, they rise like water up to that height."""
    c.save()
    if top is not None:
        c.move_to(0, top + 14)
        c.curve_to(W * 0.3, top - 42, W * 0.65, top + 42, W, top - 14)
        c.line_to(W, H)
        c.line_to(0, H)
        c.close_path()
        c.clip()
    c.set_source_rgba(*back)
    c.paint()
    shade = cairo.LinearGradient(0, GROUND - 20, 0, H)
    shade.add_color_stop_rgba(0, *ground)
    shade.add_color_stop_rgba(1, *(v * 0.95 for v in ground[:3]), 1)
    c.set_source(shade)
    c.move_to(0, GROUND + 6)
    c.curve_to(W * 0.3, GROUND - 26, W * 0.65, GROUND + 26, W, GROUND - 8)
    c.line_to(W, H)
    c.line_to(0, H)
    c.close_path()
    c.fill()
    c.restore()


def dark(name):
    return sum(rgb(SETS[name][0])[:3]) < 1.5


def draw(folder, frame):
    k = max(i for i, cut in enumerate(CUTS[:-1]) if cut <= frame)
    name = NAMES[k]
    s, left, t = (frame - CUTS[k]) / FPS, (CUTS[k + 1] - frame) / FPS, frame / FPS
    back, ground, color, _ = SETS[name]
    old = NAMES[k - 1] if k else name
    surface = cairo.ImageSurface(cairo.FORMAT_RGB24, W, H)
    c = cairo.Context(surface)
    if dark(old) != dark(name):         # day and night rise over each other
        f = ease(s / 0.8)
        if f < 1:
            scenery(c, rgb(SETS[old][0]), rgb(SETS[old][1]))
        scenery(c, rgb(back), rgb(ground), lerp(H + 50, -50, f) if f < 1 else None)
    else:
        f = ease(s / 0.7)
        scenery(c, between(SETS[old][0], back, f), between(SETS[old][1], ground, f))
    if name in ("intro", "end"):
        cover(c, folder, name, s, left, t)
    elif name in ("special", "next"):
        words(c, story.SCENES[k][2], W / 2, 560, 1700, 130, color, s, left, 0.55, center=True)
    elif name == "future":
        future(c, folder, s, left)
    elif name == "help":
        ask(c, s, left, t)
    else:
        with_window(c, folder, k, s, left, t)
    surface.flush()
    return surface


def part(job):
    folder, first, last, path = job
    ffmpeg = subprocess.Popen(["ffmpeg", "-loglevel", "error", "-y", "-f", "rawvideo", "-pix_fmt", "bgra", "-s", f"{W}x{H}",
                               "-r", str(FPS), "-i", "-", "-vf", "scale=out_color_matrix=bt709:out_range=tv",
                               "-c:v", "libx264", "-crf", "17", "-preset", "medium", "-threads", "2", "-pix_fmt", "yuv420p",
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
    jobs_by_length = sorted(jobs, key=lambda job: job[1] - job[2])
    with ProcessPoolExecutor(max(1, min(6, (os.cpu_count() or 2) // 2))) as pool:
        list(pool.map(part, jobs_by_length))
    with open(os.path.join(folder, "parts.txt"), "w") as f:
        f.writelines(f"file '{os.path.basename(job[3])}'\n" for job in jobs)
    subprocess.run(["ffmpeg", "-loglevel", "error", "-y", "-f", "concat", "-i", os.path.join(folder, "parts.txt"), "-i", extra,
                    "-c:v", "copy", "-c:a", "aac", "-b:a", "224k", "-t", str(FRAMES / FPS),
                    "-movflags", "+faststart", target], check=True)
    print(f"video: {FRAMES / FPS:.0f} seconds")


if __name__ == "__main__":
    main()
