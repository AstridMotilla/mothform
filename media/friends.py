"""Draws the four friends as small PDF pictures for the manual, and together for the README."""
import cairo
import video

LOOKS = {"ball": (0.6, -0.2), "box": (0.6, -0.2), "ring": (-0.6, -0.2), "cone": (-0.6, -0.2)}

for kind, look in LOOKS.items():
    page = cairo.PDFSurface(f"clips/{kind}.pdf", 150, 170)
    page.set_metadata(cairo.PDFMetadata.CREATE_DATE, "2026-01-01T00:00:00")  # the same file every time
    video.friend(cairo.Context(page), kind, 75, 160, 50, 1.0, look=look)
    page.finish()

banner = cairo.ImageSurface(cairo.FORMAT_ARGB32, 1200, 300)
c = cairo.Context(banner)
video.round_box(c, 0, 0, 1200, 300, 28)
c.clip()
c.scale(0.625, 0.625)
c.translate(0, -545)
video.scenery(c, video.rgb(video.PAPER), video.rgb(video.BAR))
for i, (kind, look) in enumerate(LOOKS.items()):
    video.friend(c, kind, 480 + 320 * i, video.GROUND + 50, 104, 1.0, look=look)
banner.write_to_png("pictures/friends.png")
