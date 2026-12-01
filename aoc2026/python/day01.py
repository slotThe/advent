from collections import Counter
from math import prod

with open("../inputs/day01.txt") as ls:
    c=Counter(map(int,ls)).most_common()

assert 147517440==prod(x for x,_ in c[:3])
assert 333520242==prod(x for x,_ in c[-3:])
