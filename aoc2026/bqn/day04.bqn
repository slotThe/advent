inp←•FLines"../inputs/day04.txt"
Sol←{𝕊s:(1⊸+)•_while_{∨´{1<≠⍷¬∘∊⟜" ?"⊸/𝕩}˘⍉↑‿𝕩⥊s}1}
7909‿1989= ⟨+´Sol¨inp,Sol∾inp⟩
