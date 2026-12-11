import re

for l in ["acc=2026", *open("../inputs/day11.txt"), "print(acc)"]:
    exec(l.strip() + " else acc" if "if" in l else l)

inp=[]
for f in map(lambda x:x.strip(),open("../inputs/day11.txt")):
    inp.append(re.match(r"acc = (acc|-?\d+) (\+|-) (acc|-?\d+)(?: if acc (>|<) (-?\d+))?",f).groups())

iv=[(2026,2026)]
for [a,b,c,d,e] in inp[::-1]:
    if b=="+": nv=[(x-int(c),y-int(c)) for (x,y) in iv]
    else     : nv=[(int(a)-y,int(a)-x) for (x,y) in iv]
    if not d: iv=nv; continue

    E=int(e); r=[]
    for (x,y),(nx,ny) in zip(iv,nv):
        if d=="<":
            ny=min(ny,E-1)
            if y>=max(x,E): r.append((max(x,E),y))
        if d==">":
            nx=max(nx,E+1)
            if x<=min(y,E): r.append((x,min(y,E)))
        if nx<=ny:
            r.append((nx,ny))

    r.sort()
    iv=[r[0]]
    for x,y in r[1:]:
        (lx,ly)=iv[-1]
        if x-1<=ly: iv[-1]=(lx,max(ly,y))
        else: iv.append((x,y))

two=sum(y-x+1 for (x,y) in iv); assert 193503100371580==two; print(two)
