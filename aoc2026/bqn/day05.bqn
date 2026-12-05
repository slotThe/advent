bs←((¬×+`)⊸-' '⊸=)⊸⊔ ¬∘∊⟜"[]"⊸/ ⊑•FLines"../inputs/day05.txt"
Ev←{d𝕊b: {4<≠•Repr𝕩?d;𝕩}{
  '*'‿x      : d×x-'0';
  '/'‿x      : ⌊d÷x-'0';
  "bksp"     : •ParseFloat⎊0 ¯1↓ •Repr d;
  "oct"      : {𝕩<8?𝕩;(8|𝕩)+10×𝕊⌊𝕩÷8}d;
  x‿'-'‿'>'‿y: •ParseFloat {𝕩=x?y;𝕩}¨•Repr d;
  (⊑𝕩-'0')+d×10 # [A] case
 }b
}
21013=    +´⊑{𝕊ns‿i: ⟨  ⍷⥊ns Ev⌜bs,i+1 ⟩ }•_while_{3≥1⊑𝕩} ⟨0⟩‿1
39895704= +´⊑{𝕊ns‿i: ⟨r←⍷⥊ns Ev⌜bs,r≡ns⟩ }•_while_{¬1⊑𝕩}  ⟨0⟩‿0
