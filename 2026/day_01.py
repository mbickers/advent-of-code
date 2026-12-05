import sys
from collections import Counter

lines = sys.stdin.readlines()
ids = [int(line) for line in lines]

a, b, c = [v for v, _ in Counter(ids).most_common(3)]
print(a * b * c)

*_, a, b, c = [v for v, _ in Counter(ids).most_common()]
print(a * b * c)
