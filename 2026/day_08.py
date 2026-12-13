import sys

lines = sys.stdin.readlines()
seed, start, length = [line.split()[-1] for line in lines]
start = int(start)
length = int(length)


def at(pos):
    if pos <= len(seed):
        return seed[pos - 1]

    step = int(1 / 2 + 1 / 2 * (1 - 4 * (2 + 2 * len(seed) - 2 * pos)) ** 0.5)
    step_start = lambda step: (step**2 - step) // 2 + 1 + len(seed)
    offset = step_start(step + 1) - pos - 1
    return at(step + offset)


print("".join(at(pos) for pos in range(start, start + length)))
start += 100000000000000
print("".join(at(pos) for pos in range(start, start + length)))
