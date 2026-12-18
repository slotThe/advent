⟨MP,Inverse⟩←•Import"../../util/bqn_util/bqn-libs/matrix.bqn"
inp←•FLines"../inputs/day07.txt" ⋄ AnyOf←(¯1+⊢×·+`»⊸<)∘∊˜⊔⊢
ns←⍷∾ls←('A'+↕26)⊸AnyOf¨inp                     # All names and names on a line
a←>{[x]:x;[x,y]:x-y;[x,y,z]:(2×x)-y+z}¨(≡⌜⟜ns)¨ls
b←>{⟨⟩≡𝕩?0‿0;𝕩}∘(•ParseFloat¨)¨"-0123456789"⊸AnyOf¨inp
![[18515,12864],[11803,12166]]≡ ⌊0.5+((ns⊐"SHOVEL"‿"X")⊏Inverse a) MP b

# X is at 123,456        x=(123,456)
# Y is -2,+8 from X      y=x+(-2,8) ⇔ y-x=(-2,8)
# Z is between X and Y   z=(x+y)/2  ⇔ 2z-x-y=(0,0)
