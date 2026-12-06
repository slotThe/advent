inp←(•ParseFloat¨((¯1+⊢×·+`»⊸<)∊⟜('0'+↕10))⊸⊔)¨•FLines"../inputs/day06.txt"
n←≠⍷∾inp ⋄ ns←2027⥊<⟨⟩ ⋄ {⟨a⟩‿as←1(↑⋈↓)𝕩 ⋄ {ns(a‿𝕩∾¨⊢)⌾(𝕩‿a⊸⊏)↩⋄@}¨as}¨inp # neighbours
Dst←{ l←⟨𝕩⟩ ⋄ d←2027⥊∞ # Distance from 𝕩
 { 𝕊step: d step¨⌾(l⊸⊏)↩ ⋄ l↩⍷((∾⊑⟜ns¨l)(¬∘∊/⊣)(/∞≠d)) }¨↕n ⋄ d }

m←¯1+⌊√n ⋄ cs←/{2=≠𝕩}¨ns # middle, corners
c1←Dst⊑cs ⋄ c2←Dst⊑{m=𝕩⊑c1}¨⊸/cs
535= ⊑/{⊣`⊸≡⟨m,𝕩⊑c1,𝕩⊑c2⟩}¨↕n

a‿b‿c‿d ← {⟨𝕩⊑c1,𝕩⊑c2⟩}¨1‿2‿3‿2026 ⋄ Cr←-´×⟜⌽ # cross product
x‿y‿z ← ⟨(b-d)Cr(c-d), (c-d)Cr(a-d), (a-d)Cr(b-d)⟩
41‿37≡ ((x×47‿30)+(y×29‿59)+(z×56‿35))÷(x+y+z)
