_fx←{𝔽∘⊢⍟≢⟜𝔽_𝕣∘⊢⍟≢⟜𝔽𝕩}
one←1 ⋄ two←1 ⋄ inp ← >¨ ((¯1+⊢×·+`»⊸<)∘(⟨⟩⊸≢¨)⊔⊢) •FLines"../inputs/day10.txt"

{# bfs from goals for part 1
 s←𝕩='@' ⋄ e←𝕩='S' ⋄ f←𝕩≠'#' ⋄ k←≠⥊𝕩 ⋄ dist←k-{f×𝕩⌈´⟨»𝕩,«𝕩,«˘𝕩,»˘𝕩⟩-1}_fx e×k
 one ×↩ +´s/○⥊dist

 # The worst priority queue you've ever seen.
 ei←e/○⥊(↕≢e) ⋄ b←s/○⥊(↕≢s) ⋄ H←{⌈´⊑⟜dist¨𝕩} ⋄ P←{d𝕊a: (z←d+a)⊑f? z ; 𝕩}
 q←1000⥊<⟨⟩ ⋄ i←H b ⋄ q ⟨b⟩⌾(i⊸⊑)↩ ⋄ seen←⟨⟩•HashMap⟨⟩
 {𝕊·: b≡ei? q↩⟨⟩                         # Reached goal, i is its weight
 ;𝕊·: i 1⊸+•_while_{0=≠𝕩⊑q}↩             # lowest score: i↩⊑/≠¨q but faster
      b↩⊑i⊑q ⋄ q 1⊸↓⌾(i⊸⊑)↩
      ¬seen.Has b?
        b seen.Set 1 ⋄ w←1+i-H b         # Final weight for b
        {seen.Has𝕩?@; q∾⟜⟨𝕩⟩⌾((w+H𝕩)⊸⊑)↩⋄@}∘{𝕩⊸P¨b}¨⟨1‿0,0‿1,¯1‿0,0‿¯1⟩
 ;@}•_while_{𝕊·:⟨⟩≢q}@
 two ×↩ i
}¨inp

!63951003648‿1214024760≡ one‿two
