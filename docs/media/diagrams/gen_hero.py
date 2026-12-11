"""Draws gTest1 from TP1.hs with the shortest path 0 -> 4 highlighted (distance 21).
Run: python3 gen_hero.py  -> writes hero.svg next to this script."""
import os
E=[("7","6",1),("8","2",2),("6","5",2),("0","1",4),("2","5",4),("8","6",6),("2","3",7),("7","8",7),("0","7",8),("1","2",8),("3","4",9),("5","4",10),("1","7",11),("3","5",14)]
P={"0":(150,380),"1":(390,190),"2":(680,190),"3":(950,190),"4":(1150,380),"5":(950,560),"6":(680,560),"7":(390,560),"8":(570,375)}
PATH=["0","7","6","5","4"]
on={frozenset(p) for p in zip(PATH,PATH[1:])}
W,H=1280,720
s=[f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}" font-family="Menlo, monospace">',
   f'<rect width="{W}" height="{H}" fill="#1e1b2e"/>',
   '<text x="40" y="70" fill="#e6e1f5" font-size="34" font-weight="bold">shortestPath gTest1 "0" "4"</text>',
   '<text x="40" y="110" fill="#a89fc4" font-size="22">== [["0","7","6","5","4"]]   -- distance 21</text>']
for a,b,d in E:
    (x1,y1),(x2,y2)=P[a],P[b]; hl=frozenset((a,b)) in on
    s.append(f'<line x1="{x1}" y1="{y1}" x2="{x2}" y2="{y2}" stroke="{"#f2a541" if hl else "#5a5378"}" stroke-width="{7 if hl else 3}"/>')
    mx,my=(x1+x2)/2,(y1+y2)/2
    s.append(f'<rect x="{mx-18}" y="{my-15}" width="36" height="30" rx="6" fill="#1e1b2e"/>')
    s.append(f'<text x="{mx}" y="{my+8}" text-anchor="middle" fill="{"#f2a541" if hl else "#a89fc4"}" font-size="20">{d}</text>')
for c,(x,y) in P.items():
    hl=c in PATH
    s.append(f'<circle cx="{x}" cy="{y}" r="34" fill="{"#5e3fa8" if hl else "#2d2843"}" stroke="{"#f2a541" if hl else "#8c82b0"}" stroke-width="4"/>')
    s.append(f'<text x="{x}" y="{y+10}" text-anchor="middle" fill="#ffffff" font-size="28" font-weight="bold">{c}</text>')
s.append('<text x="40" y="690" fill="#8c82b0" font-size="20">PFL TP1 · Haskell · Dijkstra (all shortest paths) and Held-Karp TSP on road maps</text>')
s.append('</svg>')
open(os.path.join(os.path.dirname(os.path.abspath(__file__)),"hero.svg"),"w").write("\n".join(s))
