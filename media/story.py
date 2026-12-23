"""The story of the MOTHFORM video. Change the words here, then run make-video.sh.

The timing follows the music: a bar has 4 beats, and a beat is 0.6 seconds.
Each scene:  name, number of bars, heading, text
"""

BEAT = 0.6
FPS = 60
CLIP_WAITS = 0.4            # seconds before a clip starts to move in its scene

SCENES = [
    ("intro", 3, "MOTHFORM", "A small 3D program that is easy from the first day."),
    # what it does
    ("shapes", 3, "Start with four shapes", "Drag a ball, a box, a ring or a cone onto the paper."),
    ("change", 3, "Make them yours", "Sliders change the size. One click changes the color. Undo takes it back."),
    ("turn", 3, "Move, turn, resize", "Right on the shape, with the mouse."),
    ("robot", 3, "Join them together", "This robot is only balls, boxes, rings and cones."),
    ("export", 3, "Take it with you", "Save a picture, a file for Blender, or a model for 3D printing."),
    # what makes it special
    ("special", 2, "What makes it special?", ""),
    ("code", 3, "Every shape is also code", "Move a slider, and its line of Lisp changes with it."),
    ("live", 4, "Build by writing, too", "Press Enter, type a line, and it appears. Undo works too."),
    ("yours", 3, "Nothing is hidden", "A scene is a short text you can read and edit. The program is free and open source."),
    # what could make it special
    ("next", 2, "What could it become?", ""),
    ("future", 6, "The engine inside can already do more", "These are not in the menus yet. They need an easy way in."),
    ("help", 4, "Help us choose the way", "Try MOTHFORM, and tell us:"),
    ("end", 3, "MOTHFORM", "Come and make something small."),
]

FUTURE = [("formula", "Surfaces from formulas"), ("growth", "Plants that grow"), ("soft", "Soft things that move")]
QUESTIONS = ["What did you try to make?", "Where did you get stuck?", "What do you wish it could do?"]
CREDITS = "by Astrid Motilla  -  based on kons-9 by Kaveh Kardan"


def scene_starts():
    """The first beat of each scene, and the number of beats in the whole video."""
    starts, beat = [], 0
    for _, bars, _, _ in SCENES:
        starts.append(beat)
        beat += 4 * bars
    return starts, beat
