import sys
from collections import Counter

program = sys.stdin.readline().strip()
colors = "roygbv"


def advance(pos, waypoint):
    target = colors.find(waypoint)
    offset = pos % 6
    diff = target - offset
    if diff > 0:
        pos += diff
    else:
        pos += 6 + diff
    return pos


pos = 0
for p in program:
    pos = advance(pos, p)

print(pos)

pos = 0
bank = Counter(program)
while bank.total():
    choice = ""
    best_maybe_next_pos = 0
    for maybe_choice in bank:
        maybe_next_pos = advance(pos, maybe_choice)
        if maybe_next_pos >= best_maybe_next_pos:
            choice = maybe_choice
            best_maybe_next_pos = maybe_next_pos
    pos = best_maybe_next_pos
    bank.subtract(choice)
    if bank[choice] == 0:
        del bank[choice]

print(pos)
