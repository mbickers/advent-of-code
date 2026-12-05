from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_04.py")

expect(
    """\
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???""",
    16,
    None,
)

expect(
    Path("04_input.txt").read_text(),
    None,
    None,
)

print("done")
