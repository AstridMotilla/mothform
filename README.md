![Ball, Box, Ring and Cone](media/pictures/friends.png)

# MOTHFORM

A small and easy 3D program. You put simple shapes on a sheet of paper, then move, turn, stretch and group them until they become something.

![A wizard made of simple shapes](media/pictures/wizard.png)

- Four shapes, a few sliders, and undo for everything
- Two examples to take apart: a wizard and a robot
- Export a picture, a 3D file for Blender, or a file for 3D printing
- Every shape is also a line of Lisp. Press Enter and type `(ball :size 2)` to make one

**[Read the manual](MOTHFORM-manual.pdf)** (10 short pages)

## Install

You need Linux with Flatpak. Download `MOTHFORM.flatpak` and open it, or:

```
flatpak install --user MOTHFORM.flatpak
```

## Help us find the way

MOTHFORM is very young and can still become many things. Try it, break it, and tell us:

- What did you try to make?
- Where did you get stuck?
- What do you wish it could do?

"I didn't understand this button" is a great answer.

## Run it from the source

You need [SBCL](https://www.sbcl.org), [Quicklisp](https://www.quicklisp.org), and the GLFW and GLU libraries.

```
sbcl --load start.lisp
```

The window opens, and the terminal becomes a live prompt. Try `(cone :height 3 :color #xc8452c)`.

| To make | Run |
|---|---|
| `MOTHFORM.flatpak` | `flatpak/make-flatpak.sh` |
| `MOTHFORM-manual.pdf` | `media/make-manual.sh` |
| `MOTHFORM-video.mp4` | `media/make-video.sh` |

The words of the video are in [`media/story.py`](media/story.py), and the manual is [`media/manual.tex`](media/manual.tex). The pictures of the program in both are taken by the program itself, with [`media/film.lisp`](media/film.lisp).

## Thanks

MOTHFORM is made by Astrid Motilla. It is based on [kons-9](https://github.com/kaveh808/kons-9) by Kaveh Kardan and its contributors. Inside, it is still kons-9, and [its own README](doc/kons-9.md) explains that part. Both are free software under the [MIT license](LICENSE).
