import sys
from pathlib import Path


class Vector:
    def __init__(self, coords):
        self.coords = tuple(coords)

    def __iter__(self):
        return iter(self.coords)

    def __getitem__(self, idx):
        return self.coords[idx]

    def __hash__(self):
        return hash(self.coords)

    def __eq__(self, other):
        return all(x == y for x, y in zip(self, other))

    def __add__(self, other):
        other = type(self)(other)
        return type(self)((x + y for x, y in zip(self, other, strict=True)))

    def __mul__(self, a):
        return type(self)(x * a for x in self)

    __rmul__ = __mul__

    def __neg__(self):
        return self * -1

    def __sub__(self, other):
        return self + -other

    def __repr__(self):
        return f"{self.coords}"

    def rot_ccw_90(self):
        return type(self)((-self[1], self[0]))


on_star = 1


def expect(f, want, input=None):
    real_input = False
    if input is None:
        input = Path(
            sys.argv[0].replace("day_", "").replace(".py", "_input.txt")
        ).read_text()
        real_input = True
    result = f(input)
    if result == want:
        message = "pass"
        if real_input:
            global on_star
            message += " " + "*" * on_star
            on_star += 1
        print(message)
    else:
        print(f"fail. got {result}, wanted {want}")
