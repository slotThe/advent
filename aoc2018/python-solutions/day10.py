import re

with open("../inputs/day10.txt", "r") as f:
    inp = [[int(l) for l in re.findall(r"-?\d+", l)] for l in f.readlines()]

# Assumption is that the minimal vertical distance yields the result and that
# we have a convex function graph shape thingy.
def sim(pts: list[list[int]]) -> int:
    def ht(n: int) -> int:
        ys = [y+vy*n for _,y,_,vy in pts]
        return max(ys)-min(ys)

    lo,hi = 0,20000
    while lo < hi:
        mi = (lo+hi)//2
        if ht(mi+1) < ht(mi): lo=mi+1
        else                : hi=mi
    return lo

s=sim(inp); plot={(x+vx*s,y+vy*s) for x,y,vx,vy in inp}; xs,ys=zip(*plot)
for y in range(min(ys), max(ys)+1):
    for x in range(min(xs), max(xs)+1):
        if (x,y) in plot:
            print("█",end="")
        else:
            print(" ",end="")
    print()

assert 10558 == s; print(s)
