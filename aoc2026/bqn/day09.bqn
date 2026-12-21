_fx←{𝔽∘⊢⍟≢⟜𝔽_𝕣∘⊢⍟≢⟜𝔽𝕩} ⋄ r←0‿1 ⋄ l←0‿¯1 ⋄ u←¯1‿0 ⋄ d←1‿0
Ds←{'|':u‿d; '-':l‿r; 'F':d‿r; '7':d‿l; 'L':u‿r; 'J':u‿l; '.':u‿d‿l‿r; ⟨⟩}
Cs←{'|':2; '-':3; 'F':5; '7':7; 'L':11; 'J':13; 0}

# a: all indices in the grid, b: all possible neighbours for an index as indices
[a,b]←⍉>(↕≢inp){⟨𝕨,{∧´(𝕩<≠inp)∾0≤𝕩}¨⊸/𝕨⊸+¨Ds𝕩⟩}¨○⥊inp←>•FLines"../inputs/day09.txt"
hm←⟨⟩•HashMap⟨⟩ ⋄ G←{hm.Get𝕩} ⋄ S←{𝕨hm.Set𝕩} ⋄ V←{hm.Values𝕩} ⋄ K←{hm.Keys𝕩}

_sol←{F _𝕣·:
 hm ↩ a •HashMap b
 {𝕊·: { 2=≠G𝕩 ? @ ; 𝕩S(⊑⟨𝕩⟩∊G)¨⊸/G𝕩 ⋄ ((2=·≠G)¨⊸/G𝕩){⟨w⟩𝕊𝕩:w F𝕩; ⟨w,v⟩𝕊𝕩:𝕩S⟨w,v⟩; @}𝕩 }¨K@
      V@
 }_fx@
 +´⥊"|-F7LJ"{(Ds𝕨)≡(G-<)𝕩? (Cs𝕨)×1+(⊑𝕩)+1000×1⊑𝕩; 0}⌜K@
}

!7949369805= ⊢_sol@
!8699156735= {n←⊑{𝕊⟨w,x⟩:⟨⊑x⊸≢¨⊸/G w, w⟩}•_while_{2≥≠G⊑𝕩}⟨𝕨,𝕩⟩ ⋄ 𝕩S(n⊸≢¨⊸/)G𝕩}_sol@
