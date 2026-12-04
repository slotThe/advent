n←1 ⋄ inp←•FLines"../inputs/day04.txt"
Sol←{n↩1⋄{∧´{1≥≠⍷ ¬∘∊⟜" ?"⊸/𝕩}˘⍉↑‿n⥊𝕩 ? n; n+↩1⋄𝕊𝕩}𝕩}
7909‿1989= ⟨+´Sol¨inp,Sol∾inp⟩
